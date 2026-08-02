#' Select accession ids.
#'
#' @param .acc Character vector of accession identifiers.
#' @param .type One accession type from the bundled prefix table.
#' @return The accessions matching `.type`.
#' @export
db_select_acc <- function(.acc, .type = "Direct submissions") {
  ref <- dbutilis_accession_prefix_table()
  prefixes <- ref$Prefix[ref$Type == .type]
  if (!length(prefixes)) {
    stop("Unknown accession type: ", .type, call. = FALSE)
  }
  pat <- paste0("^(?:", paste0(prefixes, collapse = "|"), ")$")
  cat(cli::col_br_blue(cli::style_bold(glue::glue("raw data: {len} .\n",  len = length(.acc)))))
  acc_used <- .acc[stringr::str_detect(.acc, pat) %in% TRUE]
  cat(cli::col_br_blue(cli::style_bold(glue::glue("filtered data: {len} .\n",  len = length(acc_used)))))
  acc_used
}
