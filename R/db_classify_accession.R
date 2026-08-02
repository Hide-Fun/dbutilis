#' Classify accession identifiers before metadata retrieval
#'
#' Classify accession syntax conservatively. Traditional INSDC identifiers do
#' not encode molecule type reliably, so they remain subject to metadata QC.
#'
#' @param .acc Character vector of accession identifiers.
#'
#' @return A tibble with one row per input. `insdc_type` and
#'   `prefix_database` contain the bundled legacy prefix-table match;
#'   `prefilter_action`, `filter_reason`, and `needs_metadata` describe the
#'   conservative retrieval decision.
#' @export
db_classify_accession <- function(.acc) {
  raw <- as.character(.acc)
  normalized <- toupper(trimws(raw))
  normalized[is.na(raw)] <- NA_character_

  version <- rep(NA_character_, length(normalized))
  has_version <- !is.na(normalized) & grepl("[.][0-9]+$", normalized)
  version[has_version] <- sub("^.*[.]([0-9]+)$", "\\1", normalized[has_version])
  accession <- normalized
  accession[has_version] <- sub("[.][0-9]+$", "", normalized[has_version])

  format_class <- rep("unknown", length(accession))
  namespace <- rep("unknown", length(accession))
  action <- rep("needs_metadata", length(accession))
  reason <- rep("unrecognized_accession_format", length(accession))
  needs_metadata <- rep(TRUE, length(accession))
  prefix_match <- db_match_accession_prefix(accession)
  insdc_type <- prefix_match$insdc_type
  prefix_database <- prefix_match$prefix_database

  invalid <- is.na(accession) | !nzchar(accession)
  format_class[invalid] <- "invalid"
  action[invalid] <- "exclude"
  reason[invalid] <- "missing_or_empty_accession"
  needs_metadata[invalid] <- FALSE

  mark <- function(hit, class, ns, act, why, metadata) {
    idx <- which(hit & !invalid & format_class == "unknown")
    if (length(idx)) {
      format_class[idx] <<- class
      namespace[idx] <<- ns
      action[idx] <<- act
      reason[idx] <<- why
      needs_metadata[idx] <<- metadata
    }
  }

  mark(grepl("^(NM|XM|NR|XR)_[0-9]+$", accession),
       "refseq_transcript", "RefSeq", "exclude", "transcript_refseq", FALSE)
  mark(grepl("^(NP|XP|YP|WP)_[0-9]+$", accession),
       "protein", "RefSeq", "exclude", "protein_accession", FALSE)
  mark(grepl("^(NC|NG|NT|NW|NZ|AC|AP)_[0-9]+$", accession),
       "refseq_genomic", "RefSeq", "needs_metadata", "genomic_refseq_requires_locus_qc", TRUE)

  project <- grepl("^(?:[A-Z]{4}[0-9]{8,10}|[A-Z]{6}[0-9]{9,11})$", accession)
  mark(project, "wgs_tsa_tls_project", "INSDC", "exclude", "project_sequence", FALSE)

  traditional <- grepl("^(?:[A-Z][0-9]{5,8}|[A-Z]{2}[0-9]{6,10})$", accession)
  traditional_idx <- which(traditional & format_class == "unknown")
  if (length(traditional_idx)) {
    traditional_type <- insdc_type[traditional_idx]
    traditional_db <- prefix_database[traditional_idx]

    direct <- !is.na(traditional_type) & traditional_type == "Direct submissions"
    tsa <- !is.na(traditional_type) & traditional_type == "TSA"
    other_known <- !is.na(traditional_type) & !direct & !tsa
    unknown_traditional <- is.na(traditional_type)

    idx <- traditional_idx[direct]
    format_class[idx] <- "traditional_insdc"
    namespace[idx] <- traditional_db[direct]
    action[idx] <- "needs_metadata"
    reason[idx] <- "traditional_accession_molecule_unknown"
    needs_metadata[idx] <- TRUE

    idx <- traditional_idx[tsa]
    format_class[idx] <- "tsa"
    namespace[idx] <- traditional_db[tsa]
    action[idx] <- "exclude"
    reason[idx] <- "transcriptome_shotgun_assembly"
    needs_metadata[idx] <- FALSE

    idx <- traditional_idx[other_known]
    format_class[idx] <- "traditional_non_direct"
    namespace[idx] <- traditional_db[other_known]
    action[idx] <- "exclude"
    reason[idx] <- paste0("insdc_division:", traditional_type[other_known])
    needs_metadata[idx] <- FALSE

    idx <- traditional_idx[unknown_traditional]
    format_class[idx] <- "traditional_insdc_unallocated"
    namespace[idx] <- "INSDC"
    action[idx] <- "needs_metadata"
    reason[idx] <- "traditional_accession_prefix_not_in_embedded_table"
    needs_metadata[idx] <- TRUE
  }

  tibble::tibble(
    accession_input = raw,
    accession = accession,
    version = version,
    format_class = format_class,
    namespace = namespace,
    insdc_type = insdc_type,
    prefix_database = prefix_database,
    prefilter_action = action,
    filter_reason = reason,
    needs_metadata = needs_metadata
  )
}


db_match_accession_prefix <- function(.accession) {
  prefix_table <- dbutilis_accession_prefix_table()
  insdc_type <- rep(NA_character_, length(.accession))
  prefix_database <- rep(NA_character_, length(.accession))

  for (i in seq_len(nrow(prefix_table))) {
    hit <- !is.na(.accession) & grepl(
      paste0("^(?:", prefix_table$Prefix[[i]], ")$"),
      .accession
    )
    assign <- hit & is.na(insdc_type)
    insdc_type[assign] <- prefix_table$Type[[i]]
    prefix_database[assign] <- prefix_table$Database[[i]]
  }

  tibble::tibble(
    insdc_type = insdc_type,
    prefix_database = prefix_database
  )
}


dbutilis_accession_prefix_table <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      data_environment <- new.env(parent = emptyenv())
      suppressWarnings(utils::data("acc_table", package = "dbutilis", envir = data_environment))
      if (!exists("acc_table", envir = data_environment, inherits = FALSE)) {
        stop("Bundled accession prefix table `acc_table` is unavailable.", call. = FALSE)
      }
      cache <<- get("acc_table", envir = data_environment, inherits = FALSE)
    }
    cache
  }
})
