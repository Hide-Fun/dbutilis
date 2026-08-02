#' Convert taxon IDs to an accession manifest
#'
#' Filter a potentially very large accession-to-taxid Parquet dataset using
#' Arrow before collecting the selected rows in R.
#'
#' @param .taxid Numeric taxon IDs.
#' @param .db_path Path to an accession2taxid Parquet file or dataset.
#' @param .source_snapshot Snapshot date recorded in the result.
#' @param .rule_id Stable identifier for the upstream taxonomy rule.
#' @param .source Human-readable source identifier.
#'
#' @return A typed tibble with accession, version, taxid, and provenance. The
#'   `missing_taxids` attribute contains requested taxon IDs with no records.
#' @export
db_convert_taxid2acc_table <- function(
    .taxid,
    .db_path,
    .source_snapshot = NA_character_,
    .rule_id = NA_character_,
    .source = "nucl_gb.accession2taxid") {
  taxids <- unique(suppressWarnings(as.numeric(.taxid)))
  if (anyNA(taxids)) {
    stop("`.taxid` must contain only numeric taxon IDs.", call. = FALSE)
  }

  path <- dbutilis_resolve_path(.db_path)
  dataset <- arrow::open_dataset(path)
  required <- c("accession", "accession.version", "taxid")
  dbutilis_require_columns(dataset$schema$names, required, "accession2taxid")
  taxid_column <- rlang::sym("taxid")

  if (length(taxids) == 0L) {
    out <- tibble::tibble(
      accession = character(),
      accession_version = character(),
      taxid = numeric(),
      source_snapshot = character(),
      rule_id = character(),
      source = character()
    )
    attr(out, "missing_taxids") <- numeric()
    return(out)
  }

  out <- dataset %>%
    dplyr::filter(!!taxid_column %in% taxids) %>%
    dplyr::select(dplyr::all_of(required)) %>%
    dplyr::collect()
  names(out)[names(out) == "accession.version"] <- "accession_version"
  out <- unique(out[c("accession", "accession_version", "taxid")])
  out$source_snapshot <- as.character(.source_snapshot)
  out$rule_id <- as.character(.rule_id)
  out$source <- as.character(.source)
  out <- out[order(out$accession, out$accession_version, out$taxid), , drop = FALSE]
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  attr(out, "missing_taxids") <- setdiff(taxids, unique(out$taxid))
  out
}
