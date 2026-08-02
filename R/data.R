#' INSDC accession prefix classifications
#'
#' A bundled lookup table used by the legacy accession classifiers. Prefixes
#' are regular expressions mapped to their source database and sequence type.
#'
#' @format A tibble with 35 rows and three columns:
#' \describe{
#'   \item{Prefix}{Regular expression matching an accession identifier.}
#'   \item{Database}{Source database, such as GenBank, DDBJ, or EMBL.}
#'   \item{Type}{Sequence division or submission type.}
#' }
#' @docType data
#' @keywords datasets
"acc_table"
