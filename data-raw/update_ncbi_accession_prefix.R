if (!requireNamespace("devtools", quietly = TRUE)) {
  stop("Install `devtools` before updating the accession registry.")
}

devtools::load_all(".", export_all = TRUE, quiet = TRUE)
result <- dbutilis:::dbutilis_update_accession_prefix_registry()
print(result$changes)
if (isTRUE(result$updated)) {
  message("Updated inst/extdata/acc_table.rds")
} else {
  message("NCBI accession prefix content is unchanged; RDS was not rewritten.")
}
