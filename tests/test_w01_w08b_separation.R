# Production review routing regression: monthly W01 and historical W08b must
# remain separate in the task dashboard and in export actions.
app <- paste(readLines("app.R",warn=FALSE,encoding="UTF-8"),collapse="\n")
stopifnot(
  grepl('"Citation-chasing deduplication"',app,fixed=TRUE),
  grepl('"W08b · Citation chasing"',app,fixed=TRUE),
  grepl('"Monthly bibliographic duplicate adjudication. Exports only to the current W01 checkpoint."',app,fixed=TRUE),
  grepl('w01_total,\n              w01_completed,\n              w01_remaining,',app,fixed=TRUE),
  grepl('if (length(w08b_pending_cases())>0L) "w08b_open_review" else NULL',app,fixed=TRUE),
  grepl('"W08b · historical citation chasing"',app,fixed=TRUE),
  !grepl("w01_total + if(is.null(w08b_review_queue_rv()))",app,fixed=TRUE),
  !grepl("w01_completed + length(w08b_review_decisions_rv())",app,fixed=TRUE),
  !grepl("w01_remaining + length(w08b_pending_cases())",app,fixed=TRUE)
)
dispatch <- paste(readLines("R/github_dispatch.R",warn=FALSE),collapse="\n")
w08b <- paste(readLines("R/w08b_review.R",warn=FALSE),collapse="\n")
stopifnot(
  grepl("dispatch_w01_export <- function",dispatch,fixed=TRUE),
  grepl("shiny-adjudication-dry-run-export-w01.yml",dispatch,fixed=TRUE),
  grepl("decisions_w08b_dedup",w08b,fixed=TRUE),
  grepl("queue_w08b_dedup_active",w08b,fixed=TRUE)
)
cat("PASS: W01 monthly review and W08b citation-chasing dashboard/exports are distinct\n")

# Exercise the production visibility predicate with completed W01 cases.
visibility_line <- grep("has_w01_batch <-",strsplit(app,"\n",fixed=TRUE)[[1]],value=TRUE,fixed=TRUE)
stopifnot(length(visibility_line)==1L)
predicate <- parse(text=trimws(visibility_line))
batch_id_rv <- function() "w01-run-test"
w01_all_cases_rv <- function() as.list(seq_len(4L))
w01_active_assignment_events <- function() as.list(seq_len(4L))
eval(predicate)
stopifnot(isTRUE(has_w01_batch))
w01_all_cases_rv <- function() list()
eval(predicate)
stopifnot(!isTRUE(has_w01_batch))
batch_id_rv <- function() ""
w01_all_cases_rv <- function() as.list(seq_len(4L))
eval(predicate)
stopifnot(!isTRUE(has_w01_batch))
stopifnot(
  grepl('isTRUE(w01_resolution_ready())',app,fixed=TRUE),
  grepl('"w01_mark_resolved"',app,fixed=TRUE),
  grepl('expected <- "workflow01-final-architecture"',dispatch,fixed=TRUE),
  grepl('ref = github_production_ref()',dispatch,fixed=TRUE)
)
cat("PASS: completed W01 remains visible and dispatch targets production branch\n")

local({
  source("R/w08b_review.R",local=TRUE)
  sha <- strrep("a",64)
  r <- data.frame(queue_sha256=sha,review_case_id="one",source_kind="candidate",
    source_record_id="id",action="replace_abstract",value="saved text",
    reviewer="tester",saved_at_utc="2026-12-23T00:00:00Z",stringsAsFactors=FALSE)
  other <- transform(r,queue_sha256=strrep("b",64))
  header <- r
  header[1,] <- as.list(names(r))
  for (raw in list(r,rbind(r,other),rbind(header,r,other))) {
    names(raw)<-paste0("V",seq_along(raw))
    found<-w08b_repair_rows(raw,sha)
    stopifnot(nrow(found)==1L,identical(found$value,"saved text"))
  }
  stopifnot(!nrow(w08b_repair_rows(header,sha)),!nrow(w08b_repair_rows(other,sha)),
    !nrow(w08b_repair_rows(data.frame(),sha)),
    nrow(w08b_repair_rows(transform(r,action="strip_abstract",value=NA_character_),sha))==1L)
  for(bad in list(r[,-1],transform(r,action="invalid"),transform(r,queue_sha256="bad")))
    stopifnot(inherits(try(w08b_repair_rows(bad,sha),silent=TRUE),"try-error"))
  cat("PASS: W08b headed and headerless repair registries, first row, queue isolation and invalid data\n")
})
