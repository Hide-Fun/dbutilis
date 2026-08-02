#' Classify accession identifiers before metadata retrieval
#'
#' Classify accession syntax conservatively. Traditional INSDC identifiers do
#' not encode molecule type reliably, so they remain subject to metadata QC.
#'
#' @param .acc Character vector of accession identifiers.
#'
#' @return A tibble with one row per input. `insdc_type`,
#'   `prefix_database`, and the `registry_*` columns contain the bundled NCBI
#'   prefix-registry match; `prefilter_action`, `filter_reason`, and
#'   `needs_metadata` describe the conservative retrieval decision.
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
  registry_rule_id <- prefix_match$registry_rule_id
  registry_prefix <- prefix_match$registry_prefix
  registry_accession_format <- prefix_match$registry_accession_format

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

  registry_hit <- !invalid &
    format_class == "unknown" &
    !is.na(prefix_match$registry_rule_id)
  if (any(registry_hit)) {
    format_class[registry_hit] <- prefix_match$format_class[registry_hit]
    namespace[registry_hit] <- prefix_match$prefix_database[registry_hit]
    action[registry_hit] <- prefix_match$prefilter_action[registry_hit]
    reason[registry_hit] <- prefix_match$filter_reason[registry_hit]
    needs_metadata[registry_hit] <- prefix_match$needs_metadata[registry_hit]
  }

  insdc_protein <- grepl("^[A-Z]{3}(?:[0-9]{5}|[0-9]{7})$", accession)
  mark(insdc_protein,
       "protein", "INSDC", "exclude", "protein_accession", FALSE)

  project <- grepl("^(?:[A-Z]{4}[0-9]{8,}|[A-Z]{6}[0-9]{9,})$", accession)
  mark(project, "wgs_tsa_tls_project", "INSDC", "exclude", "project_sequence", FALSE)

  traditional <- grepl(
    "^(?:[A-Z][0-9]{5}|[A-Z]{2}(?:[0-9]{6}|[0-9]{8}))$",
    accession
  )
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
    registry_rule_id = registry_rule_id,
    registry_prefix = registry_prefix,
    registry_accession_format = registry_accession_format,
    prefilter_action = action,
    filter_reason = reason,
    needs_metadata = needs_metadata
  )
}


db_match_accession_prefix <- function(
    .accession,
    .rules = dbutilis_accession_prefix_table()) {
  required <- c(
    "rule_id", "accession_prefix", "insdc_partner", "sequence_type",
    "accession_format", "prefix_kind", "prefix_literal",
    "range_common_prefix", "prefix_length", "digit_min", "digit_max",
    "digit_alt", "rule_active", "format_class", "prefilter_action",
    "filter_reason", "needs_metadata"
  )
  dbutilis_require_columns(.rules, required, ".rules")
  rules <- .rules[.rules$rule_active, , drop = FALSE]
  n <- length(.accession)
  matched_rule <- rep(NA_integer_, n)
  syntax <- !is.na(.accession) & grepl("^[A-Z]+[0-9]+$", .accession)
  alpha_prefix <- rep(NA_character_, n)
  digit_count <- rep(NA_integer_, n)
  alpha_prefix[syntax] <- sub("[0-9]+$", "", .accession[syntax])
  digit_count[syntax] <- nchar(sub("^[A-Z]+", "", .accession[syntax]))

  exact_rules <- which(rules$prefix_kind == "exact")
  if (length(exact_rules)) {
    exact_prefix <- rules$prefix_literal[exact_rules]
    if (anyDuplicated(exact_prefix)) {
      stop("Compiled registry contains duplicated exact prefixes.", call. = FALSE)
    }
    candidate <- match(alpha_prefix, exact_prefix)
    candidate_rule <- rep(NA_integer_, n)
    candidate_rule[!is.na(candidate)] <- exact_rules[candidate[!is.na(candidate)]]
    accepted <- dbutilis_accession_rule_accepts_digits(
      digit_count,
      rules,
      candidate_rule
    )
    matched_rule[accepted] <- candidate_rule[accepted]
  }

  range_rules <- which(rules$prefix_kind == "range")
  common_lengths <- sort(unique(nchar(rules$range_common_prefix[range_rules])))
  for (common_length in common_lengths) {
    target <- which(syntax & is.na(matched_rule))
    if (!length(target)) break
    current_rules <- range_rules[
      nchar(rules$range_common_prefix[range_rules]) == common_length
    ]
    rule_key <- paste(
      rules$range_common_prefix[current_rules],
      rules$prefix_length[current_rules],
      sep = "\r"
    )
    if (anyDuplicated(rule_key)) {
      stop("Compiled registry contains overlapping prefix ranges.", call. = FALSE)
    }
    input_common <- if (common_length == 0L) {
      rep("", length(target))
    } else {
      substr(alpha_prefix[target], 1L, common_length)
    }
    input_key <- paste(input_common, nchar(alpha_prefix[target]), sep = "\r")
    candidate <- match(input_key, rule_key)
    candidate_rule <- rep(NA_integer_, length(target))
    candidate_rule[!is.na(candidate)] <- current_rules[candidate[!is.na(candidate)]]
    accepted <- dbutilis_accession_rule_accepts_digits(
      digit_count[target],
      rules,
      candidate_rule
    )
    matched_rule[target[accepted]] <- candidate_rule[accepted]
  }

  character_result <- function(column) {
    result <- rep(NA_character_, n)
    hit <- !is.na(matched_rule)
    result[hit] <- as.character(rules[[column]][matched_rule[hit]])
    result
  }
  logical_result <- function(column) {
    result <- rep(NA, n)
    hit <- !is.na(matched_rule)
    result[hit] <- as.logical(rules[[column]][matched_rule[hit]])
    result
  }
  tibble::tibble(
    registry_rule_id = character_result("rule_id"),
    registry_prefix = character_result("accession_prefix"),
    registry_accession_format = character_result("accession_format"),
    insdc_type = character_result("sequence_type"),
    prefix_database = character_result("insdc_partner"),
    format_class = character_result("format_class"),
    prefilter_action = character_result("prefilter_action"),
    filter_reason = character_result("filter_reason"),
    needs_metadata = logical_result("needs_metadata")
  )
}


dbutilis_accession_rule_accepts_digits <- function(.digit_count, .rules, .index) {
  accepted <- rep(FALSE, length(.index))
  candidate <- which(!is.na(.index) & !is.na(.digit_count))
  if (!length(candidate)) return(accepted)
  selected <- .rules[.index[candidate], , drop = FALSE]
  primary <- .digit_count[candidate] >= selected$digit_min &
    .digit_count[candidate] <= selected$digit_max
  alternate <- !is.na(selected$digit_alt) &
    .digit_count[candidate] == selected$digit_alt
  accepted[candidate] <- primary | alternate
  accepted
}
