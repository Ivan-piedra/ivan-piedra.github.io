get_bq_connection <- function() {
  project <- Sys.getenv("MIMIC_PROJECT")
  dataset <- Sys.getenv("MIMIC_DATASET")
  billing <- Sys.getenv("BQ_BILLING_PROJECT")
  if (any(!nzchar(c(project, dataset, billing)))) {
    stop("Set MIMIC_PROJECT, MIMIC_DATASET and BQ_BILLING_PROJECT for an authorized workspace.")
  }
  DBI::dbConnect(bigrquery::bigquery(), project = project,
                 dataset = dataset, billing = billing)
}
