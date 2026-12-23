# Separate W08b citation-chasing ambiguity queue; never reads or writes W01 decisions.
read_w08b_review_queue <- function() {
  gs4_auth_from_env()
  ss<-sheet_id_from_env()
  tab<-"queue_w08b_dedup_active"
  if(!tab %in% sheet_names_cached(ss,refresh=TRUE))return(NULL)
  x<-googlesheets4::read_sheet(ss,sheet=tab,col_types="c")
  need<-c("batch_id","queue_sha256","case_index","review_case_id","case_json")
  if(!nrow(x)||!all(need%in%names(x)))return(NULL)
  x<-x[order(as.integer(x$case_index)),need,drop=FALSE]
  if(length(unique(x$batch_id))!=1L||length(unique(x$queue_sha256))!=1L||
    anyDuplicated(x$review_case_id))stop("Invalid W08b queue identity",call.=FALSE)
  sha<-digest::digest(paste0(paste(x$case_json,collapse="\n"),"\n"),algo="sha256",serialize=FALSE)
  if(!identical(sha,x$queue_sha256[[1]]))stop("W08b review queue checksum mismatch",call.=FALSE)
  cs<-lapply(x$case_json,jsonlite::fromJSON,simplifyVector=FALSE)
  if(!identical(vapply(cs,function(z)as.character(z$review_case_id),character(1)),x$review_case_id))
    stop("W08b review-case identities mismatch",call.=FALSE)
  list(batch_id=x$batch_id[[1]],sha=sha,cases=cs)
}
read_w08b_review_decisions <- function(sha) {
  gs4_auth_from_env()
  ss<-sheet_id_from_env();tab<-"decisions_w08b_dedup"
  if(!tab%in%sheet_names_cached(ss,refresh=TRUE))return(list())
  x<-googlesheets4::read_sheet(ss,sheet=tab,col_types="c")
  if(!nrow(x))return(list())
  x<-x[x$queue_sha256==sha,,drop=FALSE]
  lapply(seq_len(nrow(x)),function(i)as.list(x[i,,drop=FALSE]))
}

# W01 canonical builder uses deterministic modal field selection: most frequent
# normalised value, then longest original value, then stable source key.
w08b_modal_field <- function(records,field) {
  vals<-vapply(records,function(z)trimws(as.character(z[[field]] %||% ""))[1L],character(1))
  valid<-which(nzchar(vals) & !is.na(vals))
  if(!length(valid))return("")
  normal<-tolower(gsub("[[:space:]]+"," ",vals[valid]))
  counts<-table(normal)
  winners<-valid[normal %in% names(counts)[counts==max(counts)]]
  keys<-vapply(records[winners],function(z)as.character(z$w01_record_id %||% z$source_id %||% ""),character(1))
  vals[winners[order(-nchar(vals[winners],type="chars"),keys)[1L]]]
}
# The historical W01 identity is authoritative. Resolve multiple historical
# candidates by strong identifier agreement, then exact abstract/title,
# with stable record ID tie-breaking, without asking the reviewer to select a master.
w08b_historical_target <- function(case) {
  hs<-case$historical %||% list()
  cs<-case$candidates %||% list()
  if(!length(hs)||!length(cs))stop("Missing matched historical/citation records",call.=FALSE)
  scalar<-function(x)tolower(trimws(as.character(x %||% "")[1L]))
  normal<-function(x)gsub("[^[:alnum:]]+","",scalar(x))
  nd<-function(x)sub("^https?://(dx[.])?doi[.]org/","",scalar(x))
  score<-vapply(hs,function(h) {
    score<-0L
    for(c in cs) {
      if(nzchar(nd(h$doi))&&nzchar(nd(c$doi))&&identical(nd(h$doi),nd(c$doi)))score<-score+100L
      if(nzchar(normal(h$abstract))&&nchar(normal(h$abstract))>=120L &&
         identical(normal(h$abstract),normal(c$abstract)))score<-score+20L
      if(nzchar(normal(h$title))&&identical(normal(h$title),normal(c$title)))score<-score+10L
    }
    score
  },integer(1))
  ids<-vapply(hs,function(h)as.character(h$w01_record_id),character(1))
  ids[order(-score,ids)[1L]]
}

append_w08b_review_decision <- function(queue,case,decision,target,rationale,reviewer) {
  if(!decision%in%c("same_publication","different_publications","unable_to_determine"))
    stop("Unsupported W08b review decision",call.=FALSE)
  valid<-vapply(case$historical%||%list(),function(z)as.character(z$w01_record_id),character(1))
  if(decision=="same_publication")target<-w08b_historical_target(case)
  else target<-""
  prior<-read_w08b_review_decisions(queue$sha)
  if(any(vapply(prior,function(z)identical(as.character(z$review_case_id),as.character(case$review_case_id)),logical(1))))
    stop("This W08b case already has a saved decision; refresh the queue",call.=FALSE)
  now<-format(Sys.time(),"%Y-%m-%dT%H:%M:%SZ",tz="UTC")
  row<-data.frame(
    decision_id=digest::digest(paste(queue$sha,case$review_case_id,reviewer,now,sep="|"),algo="sha256",serialize=FALSE),
    review_case_id=as.character(case$review_case_id),decision=decision,target_w01_id=target,
    rationale=as.character(rationale),reviewer=as.character(reviewer),decided_at_utc=now,queue_sha256=queue$sha,
    stringsAsFactors=FALSE)
  googlesheets4::sheet_append(sheet_id_from_env(),data=row,sheet="decisions_w08b_dedup")
  invisible(as.list(row[1,,drop=FALSE]))
}


# W08b abstract repairs are an append-only audit, isolated from standard W01.
# The queue is immutable: corrections are overlays keyed to the source record.
w08b_repair_rows <- function(repairs,sha) {
  fields<-c("queue_sha256","review_case_id","source_kind","source_record_id","action","value","reviewer","saved_at_utc")
  empty<-as.data.frame(setNames(rep(list(character()),length(fields)),fields),stringsAsFactors=FALSE)
  if(!nrow(repairs))return(empty)
  if(ncol(repairs)!=length(fields))stop("Unexpected W08b repair column count")
  first<-as.character(unlist(repairs[1L,,drop=FALSE],use.names=FALSE))
  names(repairs)<-fields
  if(identical(first,fields))repairs<-repairs[-1L,,drop=FALSE]
  else if(!grepl("^[0-9a-f]{64}$",first[[1L]]))stop("Unrecognised W08b repair header")
  if(!nrow(repairs))return(empty)
  blank<-function(x)is.na(x)|!nzchar(trimws(x))
  nonempty<-!apply(repairs,1L,function(x)all(blank(x)))
  repairs<-repairs[nonempty,,drop=FALSE]
  if(!nrow(repairs))return(empty)
  if(any(!grepl("^[0-9a-f]{64}$",repairs$queue_sha256))||
     any(blank(repairs$review_case_id)|blank(repairs$source_record_id)|blank(repairs$reviewer)|blank(repairs$saved_at_utc))||
     any(!repairs$source_kind%in%c("candidate","historical"))||
     any(!repairs$action%in%c("replace_abstract","strip_abstract"))||
     any(repairs$action=="replace_abstract"&blank(repairs$value))||
     any(repairs$action=="strip_abstract"&!blank(repairs$value)))
    stop("Invalid abstract repair row; W08b review stopped")
  repairs[repairs$queue_sha256==sha,,drop=FALSE]
}
read_w08b_abstract_repairs <- function(queue_sha) {
  gs4_auth_from_env()
  ss <- sheet_id_from_env()
  tab <- "repairs_w08b_dedup"
  if (!tab %in% sheet_names_cached(ss, refresh=TRUE)) return(list())
  # Legacy tabs start with a repair. Read row one as data until verified.
  raw <- googlesheets4::read_sheet(ss,sheet=tab,col_names=FALSE,col_types="c")
  rows <- w08b_repair_rows(as.data.frame(raw),queue_sha)
  lapply(seq_len(nrow(rows)), function(i) as.list(rows[i,,drop=FALSE]))
}
append_w08b_abstract_repair <- function(queue, case, source_kind, record, action, value, reviewer) {
  if (!source_kind %in% c("candidate","historical") ||
      !action %in% c("replace_abstract","strip_abstract"))
    stop("Invalid W08b abstract repair type",call.=FALSE)
  source_id <- if (identical(source_kind,"candidate"))
    as.character(record$source_id %||% "") else as.character(record$w01_record_id %||% "")
  if (!nzchar(source_id)) stop("Record has no stable identifier",call.=FALSE)
  if (!source_kind %in% c("candidate","historical") ||
      !any(vapply(case[[if(source_kind=="candidate")"candidates" else "historical"]] %||% list(),
        function(z) identical(as.character(z[[if(source_kind=="candidate")"source_id" else "w01_record_id"]] %||% ""),source_id),
        logical(1)))) stop("W08b repair source identity is not in current case",call.=FALSE)
  gs4_auth_from_env()
  ss <- sheet_id_from_env()
  tab <- "repairs_w08b_dedup"
  new_tab <- !tab %in% sheet_names_cached(ss,refresh=TRUE)
  row <- data.frame(queue_sha256=queue$sha,review_case_id=as.character(case$review_case_id),
    source_kind=source_kind,source_record_id=source_id,
    action=action,value=if(action=="strip_abstract")"" else as.character(value),
    reviewer=as.character(reviewer),saved_at_utc=format(Sys.time(),"%Y-%m-%dT%H:%M:%SZ",tz="UTC"),
    stringsAsFactors=FALSE)
  if(new_tab) {
    sheet_add_cached(ss,tab)
    googlesheets4::range_write(ss,data=row,sheet=tab,range="A1",col_names=TRUE)
  } else googlesheets4::sheet_append(ss,data=row,sheet=tab)
  invisible(as.list(row[1,,drop=FALSE]))
}
