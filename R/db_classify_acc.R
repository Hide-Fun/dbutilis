#' Count accession identifiers by legacy INSDC type
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `db_classify_acc()` is soft-deprecated. Use [db_classify_accession()] and
#' aggregate its `insdc_type` column instead. This compatibility wrapper now
#' delegates all identifier classification to `db_classify_accession()`.
#'
#' @param .acc Character vector of accession identifiers.
#' @return A tibble giving the number of accessions in each legacy INSDC type,
#'   plus an `others` row for identifiers not matched by the prefix table.
#' @keywords internal
#' @export
db_classify_acc <- function(.acc) {
  lifecycle::deprecate_soft(
    "0.1.0",
    "db_classify_acc()",
    "db_classify_accession()",
    details = "Aggregate the `insdc_type` column for legacy counts."
  )

  classified <- db_classify_accession(.acc)
  ref <- dbutilis_accession_prefix_table()
  type <- unique(ref$sequence_type)
  classify <- lapply(type, function(current_type) {
    classified$insdc_type[
      classified$insdc_type == current_type & !is.na(classified$insdc_type)
    ]
  })
  classify_len <- vapply(classify, length, numeric(1L))
  unclassify_len <- sum(is.na(classified$insdc_type))
  type <- c(type, "others")
  len <- c(classify_len, unclassify_len)
  tibble::tibble(len = len, type = type)
}
