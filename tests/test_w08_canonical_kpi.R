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
