#' Select accession identifiers by legacy INSDC type
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `db_select_acc()` is soft-deprecated. Use [db_classify_accession()] and
#' filter its `insdc_type` column instead. This compatibility wrapper returns
#' the original identifiers whose canonical classification matches `.type`.
#'
#' @param .acc Character vector of accession identifiers.
#' @param .type One accession type from the bundled NCBI prefix registry.
#' @return The accessions matching `.type`.
#' @keywords internal
#' @export
db_select_acc <- function(.acc, .type = "Direct submissions") {
  lifecycle::deprecate_soft(
    "0.1.0",
    "db_select_acc()",
    "db_classify_accession()",
    details = "Filter the `insdc_type` column for legacy selections."
  )

  ref <- dbutilis_accession_prefix_table()
  if (!.type %in% ref$sequence_type) {
    stop("Unknown accession type: ", .type, call. = FALSE)
  }
  classified <- db_classify_accession(.acc)
  cat(cli::col_br_blue(cli::style_bold(glue::glue("raw data: {len} .\n",  len = length(.acc)))))
  acc_used <- .acc[
    classified$insdc_type == .type & !is.na(classified$insdc_type)
  ]
  cat(cli::col_br_blue(cli::style_bold(glue::glue("filtered data: {len} .\n",  len = length(acc_used)))))
  acc_used
}
