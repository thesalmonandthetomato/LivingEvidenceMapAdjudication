source("app.R", local = FALSE)

td <- tempfile("w08-kpi-")
dir.create(td, recursive = TRUE)
registry <- file.path(td, "zenodo_registry.csv")
pointer_dir <- file.path(td, "zenodo")
dir.create(pointer_dir)

write.csv(
  data.frame(
    source_run_id = c("111", "222"),
    status = c("superseded", "authoritative"),
    stringsAsFactors = FALSE
  ),
  registry,
  row.names = FALSE
)

jsonlite::write_json(
  list(
    source_github_run_id = "222",
    canonical_records = 21493L,
    doi = "10.5281/zenodo.test"
  ),
  file.path(pointer_dir, "run-222.json"),
  auto_unbox = TRUE,
  pretty = TRUE
)

x <- read_authoritative_w08_metrics(registry, pointer_dir)
stopifnot(
  identical(x$canonical_records, 21493L),
  identical(x$source_run_id, "222"),
  identical(x$doi, "10.5281/zenodo.test")
)

stopifnot(!w08_status_is_final(list(completed_through = "8")))
stopifnot(w08_status_is_final(list(completed_through = "9")))
stopifnot(w08_status_is_final(list(completed_through = "11")))

bad <- read.csv(registry, stringsAsFactors = FALSE)
bad$status <- "superseded"
write.csv(bad, registry, row.names = FALSE)
failed <- FALSE
tryCatch(
  read_authoritative_w08_metrics(registry, pointer_dir),
  error = function(e) failed <<- TRUE
)
stopifnot(failed)

app_src <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
stopifnot(grepl("fmt_pipeline_n(canonical_value)", app_src, fixed = TRUE))
stopifnot(grepl('if (isTRUE(canonical_current)) "current" else if (w08_finalised) "unavailable: W08 source mismatch" else "pre-update"', app_src, fixed = TRUE))

cat("PASS: authoritative W08 canonical KPI contract\n")


# Current-update citation KPI display contract and stale-lineage rejection.
p <- list(update_id="test-update",workflow_w01_run_id="111",workflow_w08_run_id="222")
m <- list(schema="w08b-citation-kpis-v1",update_id="test-update",new_candidates=12L,
  ambiguous_candidates=3L,candidate_status="provisional",included_articles=NULL)
reader <- function(path,ref) {
  stopifnot(path=="docs/workflow08b/kpis/test-update.json",ref=="workflow01-final-architecture")
  jsonlite::toJSON(m,auto_unbox=TRUE,null="null")
}
stopifnot(read_citation_chasing_metrics(p,reader)$new_candidates==12L)
stopifnot(is.null(read_citation_chasing_metrics(p,reader)$included_articles))
m$candidate_status <- "final";m$ambiguous_candidates<-0L
m$supplemental_w01_run_id<-"111";m$included_articles<-4L;m$final_w08_run_id<-"222"
stopifnot(read_citation_chasing_metrics(p,reader)$included_articles==4L)
m$final_w08_run_id<-"999"
stopifnot(is.null(read_citation_chasing_metrics(p,reader)$included_articles))
m$supplemental_w01_run_id<-"999"
stopifnot(is.null(read_citation_chasing_metrics(p,reader)))
labels<-c('"Topics"','"New cit. chas. results"','"Included cit. chas. articles"','"Canonical database"')
pos<-vapply(labels,function(x)regexpr(x,app_src,fixed=TRUE)[[1L]],integer(1))
stopifnot(all(pos>0L),all(diff(pos)>0L),grepl('"5. Species"',app_src,fixed=TRUE),!grepl('"5. Code"',app_src,fixed=TRUE))
cat("PASS: citation KPI rendering contract and provenance checks\n")

# Reproduce the second W01 pass without accessing GitHub or Sheets.
local({
  first <- jsonlite::fromJSON('{"schema":"living-evidence-map-current-run-status-v1","update_id":"w00-run-50501289208","workflow_runs":{"W00":"50501289208","W01":"50632586452","W02":"50745950630","W03":"50752115903","W04":"50756582913","W05":"50826881560","W06":"50826881560","W07":"50826881560","W08":"50854177023"},"counts":{"search_results":218568,"gross_search_results":236058,"deduplicated_records":101493,"enriched_records":13339,"retraction_exclusions":41,"screened_include":30080,"screened_exclude":71372,"species_records":30080,"geography":{"with":10542,"without":19030},"topics":{"with":29247,"without":325}},"baseline":{"previous_counts":{"search_results":217917,"gross_search_results":216399,"deduplicated_records":101229,"enriched_records":13318,"retraction_exclusions":40,"screened_include":29919,"screened_exclude":71270,"species_records":29919,"geography":{"with":10484,"without":18927},"topics":{"with":29086,"without":325}}},"progress":{"W00":{"status":"complete"},"W01":{"status":"complete"},"W02":{"status":"complete"},"W03":{"status":"complete"},"W04":{"status":"complete"},"W05":{"status":"complete"},"W06":{"status":"complete"},"W07":{"status":"complete"},"W08":{"status":"complete"},"W09":{"status":"active"},"W10":{"status":"pending"},"current_stage":"W08","completed_through":9,"active_position":10,"status_label":"Final adjudication complete; awaiting report build"},"search":{"search_results":651}}',simplifyVector=FALSE)
  live <- pipeline_status_fields(first)
  live$workflow_w01_run_id <- "51287768545"
  live$search_results_total <- "224819"
  live$deduplicated_records <- "104000"
  live$completed_through <- "2"
  live$active_workflow <- "3"
  z <- list(schema="w08b-citation-kpis-v1",update_id=live$update_id,
    original_w01_run_id=first$workflow_runs$W01,supplemental_w01_run_id=live$workflow_w01_run_id,
    baseline_membership_commit=strrep("a",40),new_candidates=2507L,ambiguous_candidates=0L,candidate_status="final")
  reader <- function(path,ref) jsonlite::toJSON(z,auto_unbox=TRUE)
  metrics <- read_citation_display(live,reader,function(commit) first)
  view <- citation_summary_status(live,metrics)
  stopifnot(view$search_results_total=="218568",view$search_results_update=="651",
    view$deduplicated_records=="101493",view$deduplicated_update=="264",
    view$completed_through=="8",view$active_workflow=="9",!w08_status_is_final(view),
    grepl("enrichment",view$status_label),grepl("2,507",view$status_label),
    live$completed_through=="2",identical(citation_summary_status(live,NULL),live))
  bad <- first
  bad$update_id <- "older-update"
  rejected <- read_citation_display(live,reader,function(commit) bad)
  stopifnot(is.null(rejected$search_pass),citation_summary_status(live,rejected)$search_results_total=="")
  metrics$included_articles <- 0L
  live$completed_through <- "9"
  live$active_workflow <- "10"
  view <- citation_summary_status(live,metrics)
  stopifnot(w08_status_is_final(view),view$active_workflow=="10",view$search_results_total=="218568")
  cat("PASS: database summary stays fixed during W08b and reporting resumes after final outcomes\n")
})
