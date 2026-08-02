#' Convert taxid to accession ids.
#'
#' @param .taxid taxids.
#' @param .db_path database path.
#' @export
db_convert_taxid2acc <- function(.taxid, .db_path) {
  cat(cli::col_br_blue(cli::style_bold("convert taxid to accession id.\n")))
  manifest <- db_convert_taxid2acc_table(
    .taxid = .taxid,
    .db_path = .db_path
  )
  manifest$accession
}
