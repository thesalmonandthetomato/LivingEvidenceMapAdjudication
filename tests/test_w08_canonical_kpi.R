undefined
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
