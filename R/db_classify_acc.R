#' Classify accession ids.
#'
#' @param .acc accession ids.
#' @return A tibble giving the number of accessions in each legacy INSDC type,
#'   plus an `others` row for identifiers not matched by the prefix table.
#' @export
db_classify_acc <- function(.acc) {
  ref <- dbutilis_accession_prefix_table()
  type <- unique(ref$Type)
  classify <- lapply(type, function(current_type) {
    prefixes <- ref$Prefix[ref$Type == current_type]
    pattern <- paste0("^(?:", paste0(prefixes, collapse = "|"), ")$")
    .acc[stringr::str_detect(.acc, pattern) %in% TRUE]
  })
  classify_len <- vapply(classify, length, numeric(1L))
  unclassify <- .acc[!.acc %in% unlist(classify)]
  unclassify_len <- length(unclassify)
  type <- c(type, "others")
  len <- c(classify_len, unclassify_len)
  tibble::tibble(len = len, type = type)
}
