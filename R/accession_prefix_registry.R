#' Inspect the bundled NCBI accession prefix registry
#'
#' The registry is stored as one RDS file containing the normalized source
#' table, compiled classification rules, and a provenance manifest. Ordinary
#' package use is offline; refreshing the RDS is an explicit development step.
#'
#' @param .component One of `"source_table"`, `"rules"`, or `"manifest"`.
#'
#' @return The requested registry component.
#' @export
db_accession_prefix_registry <- function(
    .component = c("source_table", "rules", "manifest")) {
  .component <- match.arg(.component)
  registry <- dbutilis_read_accession_prefix_registry()
  registry[[.component]]
}


dbutilis_accession_registry_path <- function() {
  path <- system.file(
    "extdata", "acc_table.rds",
    package = "dbutilis"
  )
  if (!nzchar(path)) {
    stop(
      "Bundled accession prefix registry `acc_table.rds` is unavailable.",
      call. = FALSE
    )
  }
  path
}


dbutilis_read_accession_prefix_registry <- function(
    .path = dbutilis_accession_registry_path()) {
  if (!file.exists(.path)) {
    stop("Accession prefix registry does not exist: ", .path, call. = FALSE)
  }
  registry <- readRDS(.path)
  dbutilis_validate_accession_registry(registry)
  registry
}


dbutilis_accession_prefix_table <- function() {
  db_accession_prefix_registry("rules")
}


dbutilis_normalize_accession_source <- function(.source_table) {
  required <- c(
    "accession_prefix", "insdc_partner", "sequence_type",
    "accession_format"
  )
  dbutilis_require_columns(.source_table, required, ".source_table")
  source <- as.data.frame(
    .source_table[, required, drop = FALSE],
    stringsAsFactors = FALSE
  )
  normalize_text <- function(x) {
    x <- as.character(x)
    x <- trimws(gsub("[[:space:]]+", " ", x))
    x[!is.na(x) & !nzchar(x)] <- NA_character_
    x
  }
  source[] <- lapply(source, normalize_text)
  source <- source[order(source$accession_prefix, na.last = TRUE), , drop = FALSE]
  rownames(source) <- NULL

  if (anyNA(source$accession_prefix) ||
      anyNA(source$insdc_partner) ||
      anyNA(source$sequence_type)) {
    stop(
      "NCBI accession source has missing prefix, partner, or sequence type.",
      call. = FALSE
    )
  }
  duplicated_prefix <- unique(
    source$accession_prefix[duplicated(source$accession_prefix)]
  )
  if (length(duplicated_prefix)) {
    stop(
      "NCBI accession source has duplicated prefix(es): ",
      paste(duplicated_prefix, collapse = ", "),
      call. = FALSE
    )
  }
  tibble::as_tibble(source)
}


dbutilis_accession_source_sha256 <- function(.source_table) {
  source <- dbutilis_normalize_accession_source(.source_table)
  encode <- function(x) ifelse(is.na(x), "<NA>", x)
  lines <- c(
    paste(names(source), collapse = "\t"),
    apply(
      as.data.frame(lapply(source, encode), stringsAsFactors = FALSE),
      1L,
      paste,
      collapse = "\t"
    )
  )
  digest::digest(
    paste(lines, collapse = "\n"),
    algo = "sha256",
    serialize = FALSE
  )
}


dbutilis_parse_ncbi_accession_prefix_html <- function(.html) {
  html <- if (is.raw(.html)) rawToChar(.html) else as.character(.html)
  if (length(html) != 1L || is.na(html) || !nzchar(html)) {
    stop("`.html` must contain one non-empty HTML document.", call. = FALSE)
  }
  document <- xml2::read_html(html)
  table <- xml2::xml_find_first(
    document,
    "//div[@id='maincontent']//table[1]"
  )
  if (inherits(table, "xml_missing")) {
    stop("NCBI accession prefix table was not found in the HTML.", call. = FALSE)
  }
  rows <- xml2::xml_find_all(table, ".//tr")
  if (length(rows) < 2L) {
    stop("NCBI accession prefix table contains no data rows.", call. = FALSE)
  }
  extract_cells <- function(row) {
    cells <- xml2::xml_find_all(row, "./th | ./td")
    values <- trimws(gsub(
      "[[:space:]]+", " ",
      xml2::xml_text(cells)
    ))
    if (length(values) != 4L) {
      stop(
        "Every NCBI accession prefix row must contain four cells.",
        call. = FALSE
      )
    }
    values
  }
  values <- lapply(rows, extract_cells)
  expected_header <- c(
    "Accession Prefix", "INSDC Partner", "Sequence Type",
    "Accession Format"
  )
  if (!identical(values[[1L]], expected_header)) {
    stop(
      "Unexpected NCBI accession prefix table header: ",
      paste(values[[1L]], collapse = " | "),
      call. = FALSE
    )
  }
  source <- as.data.frame(
    do.call(rbind, values[-1L]),
    stringsAsFactors = FALSE
  )
  names(source) <- c(
    "accession_prefix", "insdc_partner", "sequence_type",
    "accession_format"
  )
  source[source == ""] <- NA_character_
  modified_node <- xml2::xml_find_first(
    document,
    "//meta[@name='modified']"
  )
  source_modified <- if (inherits(modified_node, "xml_missing")) {
    NA_character_
  } else {
    xml2::xml_attr(modified_node, "content")
  }
  list(
    source_table = dbutilis_normalize_accession_source(source),
    source_modified = source_modified
  )
}


dbutilis_compile_prefix_spec <- function(.prefix) {
  if (!grepl("-", .prefix, fixed = TRUE)) {
    if (!grepl("^[A-Z]+$", .prefix)) {
      stop("Unsupported accession prefix: ", .prefix, call. = FALSE)
    }
    return(list(
      prefix_kind = "exact",
      prefix_pattern = .prefix,
      prefix_literal = .prefix,
      range_common_prefix = NA_character_,
      prefix_length = nchar(.prefix)
    ))
  }

  bounds <- strsplit(.prefix, "-", fixed = TRUE)[[1L]]
  if (length(bounds) != 2L || nchar(bounds[[1L]]) != nchar(bounds[[2L]])) {
    stop("Unsupported accession prefix range: ", .prefix, call. = FALSE)
  }
  start_chars <- strsplit(bounds[[1L]], "", fixed = TRUE)[[1L]]
  end_chars <- strsplit(bounds[[2L]], "", fixed = TRUE)[[1L]]
  differing <- which(start_chars != end_chars)
  if (!length(differing)) {
    stop("Accession prefix range has identical bounds: ", .prefix, call. = FALSE)
  }
  common_length <- if (length(differing)) min(differing) - 1L else length(start_chars)
  common <- if (common_length) {
    paste(start_chars[seq_len(common_length)], collapse = "")
  } else {
    ""
  }
  start_suffix <- start_chars[seq.int(common_length + 1L, length(start_chars))]
  end_suffix <- end_chars[seq.int(common_length + 1L, length(end_chars))]
  if (!length(start_suffix) ||
      !all(start_suffix == "A") ||
      !all(end_suffix == "Z")) {
    stop(
      "Only canonical A-Z accession prefix ranges are supported: ",
      .prefix,
      call. = FALSE
    )
  }
  list(
    prefix_kind = "range",
    prefix_pattern = paste0(common, "[A-Z]{", length(start_suffix), "}"),
    prefix_literal = NA_character_,
    range_common_prefix = common,
    prefix_length = length(start_chars)
  )
}


dbutilis_compile_accession_format <- function(.format) {
  if (is.na(.format) || !nzchar(.format)) {
    return(list(
      rule_active = FALSE,
      digit_pattern = NA_character_,
      digit_min = NA_integer_,
      digit_max = NA_real_,
      digit_alt = NA_integer_,
      compile_status = "inactive",
      compile_reason = "source_accession_format_missing"
    ))
  }
  matches <- regmatches(
    .format,
    gregexpr("[+][0-9]+", .format, perl = TRUE)
  )[[1L]]
  lengths <- as.integer(sub("[+]", "", matches))
  if (!length(lengths) || anyNA(lengths) || length(lengths) > 2L) {
    stop("Unsupported NCBI accession format: ", .format, call. = FALSE)
  }
  unbounded <- grepl("or more", .format, fixed = TRUE)
  if (unbounded && length(lengths) != 1L) {
    stop("Ambiguous unbounded accession format: ", .format, call. = FALSE)
  }
  if (unbounded) {
    digit_pattern <- paste0("[0-9]{", lengths[[1L]], ",}")
    digit_min <- lengths[[1L]]
    digit_max <- Inf
    digit_alt <- NA_integer_
  } else if (length(lengths) == 2L) {
    digit_pattern <- paste0(
      "(?:[0-9]{", lengths[[1L]], "}|[0-9]{", lengths[[2L]], "})"
    )
    digit_min <- lengths[[1L]]
    digit_max <- lengths[[1L]]
    digit_alt <- lengths[[2L]]
  } else {
    digit_pattern <- paste0("[0-9]{", lengths[[1L]], "}")
    digit_min <- lengths[[1L]]
    digit_max <- lengths[[1L]]
    digit_alt <- NA_integer_
  }
  list(
    rule_active = TRUE,
    digit_pattern = digit_pattern,
    digit_min = as.integer(digit_min),
    digit_max = as.numeric(digit_max),
    digit_alt = as.integer(digit_alt),
    compile_status = "compiled",
    compile_reason = NA_character_
  )
}


dbutilis_accession_prefilter_policy <- function(.sequence_type) {
  type <- tolower(.sequence_type)
  direct <- grepl("direct submissions", type, fixed = TRUE)
  protein <- grepl("protein", type, fixed = TRUE)
  tsa <- !protein & grepl("tsa", type, fixed = TRUE)
  wgs_tls <- !protein & !tsa & grepl("wgs|tls", type)
  project <- grepl(
    "sra |bioproject|biosample|genome projects|other projects",
    type
  )
  transcript <- grepl("est|cdna|cDNA|htc", type, ignore.case = TRUE)

  format_class <- rep("traditional_non_direct", length(type))
  action <- rep("exclude", length(type))
  reason <- paste0("insdc_division:", .sequence_type)
  needs_metadata <- rep(FALSE, length(type))

  format_class[transcript] <- "transcript_related"
  reason[transcript] <- "transcript_related_accession"
  format_class[project] <- "project_identifier"
  reason[project] <- "non_sequence_project_identifier"
  format_class[wgs_tls] <- "wgs_tsa_tls_project"
  reason[wgs_tls] <- "project_sequence"
  format_class[tsa] <- "tsa"
  reason[tsa] <- "transcriptome_shotgun_assembly"
  format_class[protein] <- "protein"
  reason[protein] <- "protein_accession"
  format_class[direct] <- "traditional_insdc"
  action[direct] <- "needs_metadata"
  reason[direct] <- "traditional_accession_molecule_unknown"
  needs_metadata[direct] <- TRUE

  tibble::tibble(
    format_class = format_class,
    prefilter_action = action,
    filter_reason = reason,
    needs_metadata = needs_metadata
  )
}


dbutilis_compile_accession_rules <- function(.source_table) {
  source <- dbutilis_normalize_accession_source(.source_table)
  policy <- dbutilis_accession_prefilter_policy(source$sequence_type)
  rows <- lapply(seq_len(nrow(source)), function(i) {
    prefix <- dbutilis_compile_prefix_spec(source$accession_prefix[[i]])
    format <- dbutilis_compile_accession_format(source$accession_format[[i]])
    pattern <- if (isTRUE(format$rule_active)) {
      paste0("^", prefix$prefix_pattern, format$digit_pattern, "$")
    } else {
      NA_character_
    }
    tibble::tibble(
      rule_id = paste0("ncbi_acc_prefix:", source$accession_prefix[[i]]),
      accession_prefix = source$accession_prefix[[i]],
      insdc_partner = source$insdc_partner[[i]],
      sequence_type = source$sequence_type[[i]],
      accession_format = source$accession_format[[i]],
      accession_pattern = pattern,
      prefix_kind = prefix$prefix_kind,
      prefix_literal = prefix$prefix_literal,
      range_common_prefix = prefix$range_common_prefix,
      prefix_length = as.integer(prefix$prefix_length),
      digit_min = format$digit_min,
      digit_max = format$digit_max,
      digit_alt = format$digit_alt,
      rule_priority = if (prefix$prefix_kind == "exact") 1L else 2L,
      rule_active = format$rule_active,
      compile_status = format$compile_status,
      compile_reason = format$compile_reason,
      format_class = policy$format_class[[i]],
      prefilter_action = policy$prefilter_action[[i]],
      filter_reason = policy$filter_reason[[i]],
      needs_metadata = policy$needs_metadata[[i]]
    )
  })
  rules <- dplyr::bind_rows(rows)
  active_patterns <- rules$accession_pattern[rules$rule_active]
  compiles <- vapply(active_patterns, function(pattern) {
    !inherits(
      try(grepl(pattern, "", perl = TRUE), silent = TRUE),
      "try-error"
    )
  }, logical(1L))
  if (!all(compiles)) {
    stop(
      "Compiled accession rule(s) contain invalid regular expressions: ",
      paste(active_patterns[!compiles], collapse = ", "),
      call. = FALSE
    )
  }
  rules
}


dbutilis_build_accession_prefix_registry <- function(
    .source_table,
    .source_url,
    .source_modified = NA_character_,
    .retrieved_at = format(
      Sys.time(),
      tz = "UTC",
      format = "%Y-%m-%dT%H:%M:%SZ"
    )) {
  source <- dbutilis_normalize_accession_source(.source_table)
  rules <- dbutilis_compile_accession_rules(source)
  registry <- list(
    manifest = list(
      schema_version = 1L,
      source_url = as.character(.source_url),
      source_modified = as.character(.source_modified),
      retrieved_at = as.character(.retrieved_at),
      normalized_sha256 = dbutilis_accession_source_sha256(source),
      record_count = as.integer(nrow(source))
    ),
    source_table = source,
    rules = rules
  )
  dbutilis_validate_accession_registry(registry)
  registry
}


dbutilis_validate_accession_registry <- function(.registry) {
  if (!is.list(.registry) ||
      !all(c("manifest", "source_table", "rules") %in% names(.registry))) {
    stop(
      "Accession registry must contain manifest, source_table, and rules.",
      call. = FALSE
    )
  }
  manifest <- .registry$manifest
  required_manifest <- c(
    "schema_version", "source_url", "source_modified", "retrieved_at",
    "normalized_sha256", "record_count"
  )
  if (!is.list(manifest) ||
      !all(required_manifest %in% names(manifest))) {
    stop("Accession registry manifest is incomplete.", call. = FALSE)
  }
  source <- dbutilis_normalize_accession_source(.registry$source_table)
  if (!identical(as.integer(manifest$record_count), as.integer(nrow(source)))) {
    stop("Accession registry row count does not match its manifest.", call. = FALSE)
  }
  expected_hash <- dbutilis_accession_source_sha256(source)
  if (!identical(as.character(manifest$normalized_sha256), expected_hash)) {
    stop("Accession registry content hash does not match its manifest.", call. = FALSE)
  }
  required_rules <- c(
    "rule_id", "accession_prefix", "accession_pattern", "prefix_kind",
    "prefix_literal", "range_common_prefix", "prefix_length", "digit_min",
    "digit_max", "digit_alt", "rule_active", "compile_status",
    "compile_reason", "format_class", "prefilter_action", "filter_reason",
    "needs_metadata"
  )
  dbutilis_require_columns(.registry$rules, required_rules, ".registry$rules")
  if (nrow(.registry$rules) != nrow(source)) {
    stop("Accession registry rules do not align with the source table.", call. = FALSE)
  }
  active <- .registry$rules$rule_active
  if (anyNA(active) || any(is.na(.registry$rules$accession_pattern[active]))) {
    stop("Active accession rules must have compiled patterns.", call. = FALSE)
  }
  patterns_compile <- vapply(
    .registry$rules$accession_pattern[active],
    function(pattern) {
      !inherits(
        try(grepl(pattern, "", perl = TRUE), silent = TRUE),
        "try-error"
      )
    },
    logical(1L)
  )
  if (!all(patterns_compile)) {
    stop("Accession registry contains invalid compiled patterns.", call. = FALSE)
  }
  invisible(TRUE)
}


dbutilis_fetch_accession_prefix_html <- function(.url) {
  handle <- curl::new_handle(
    timeout = 120,
    useragent = "dbutilis accession-prefix-registry updater"
  )
  curl::curl_fetch_memory(.url, handle = handle)
}


dbutilis_registry_diff <- function(.old_source, .new_source) {
  old <- dbutilis_normalize_accession_source(.old_source)
  new <- dbutilis_normalize_accession_source(.new_source)
  added <- setdiff(new$accession_prefix, old$accession_prefix)
  removed <- setdiff(old$accession_prefix, new$accession_prefix)
  common <- intersect(old$accession_prefix, new$accession_prefix)
  old_common <- old[match(common, old$accession_prefix), , drop = FALSE]
  new_common <- new[match(common, new$accession_prefix), , drop = FALSE]
  same_value <- function(x, y) {
    (is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y)
  }
  changed <- !Reduce(
    `&`,
    Map(
      same_value,
      old_common[c("insdc_partner", "sequence_type", "accession_format")],
      new_common[c("insdc_partner", "sequence_type", "accession_format")]
    )
  )
  tibble::tibble(
    change = c("added", "removed", "changed"),
    count = as.integer(c(length(added), length(removed), sum(changed)))
  )
}


dbutilis_update_accession_prefix_registry <- function(
    .url = "https://www.ncbi.nlm.nih.gov/genbank/acc_prefix/",
    .path = file.path("inst", "extdata", "acc_table.rds"),
    .fetch = dbutilis_fetch_accession_prefix_html) {
  response <- .fetch(.url)
  if (is.raw(response)) {
    content <- response
  } else if (is.list(response) && is.raw(response$content)) {
    if (!is.null(response$status_code) &&
        !response$status_code %in% 200:299) {
      stop(
        "NCBI accession prefix request failed with HTTP ",
        response$status_code,
        call. = FALSE
      )
    }
    content <- response$content
  } else {
    stop("Registry fetcher returned an unsupported response.", call. = FALSE)
  }
  parsed <- dbutilis_parse_ncbi_accession_prefix_html(content)
  registry <- dbutilis_build_accession_prefix_registry(
    parsed$source_table,
    .source_url = .url,
    .source_modified = parsed$source_modified
  )

  if (file.exists(.path)) {
    old_registry <- readRDS(.path)
    dbutilis_validate_accession_registry(old_registry)
    changes <- dbutilis_registry_diff(
      old_registry$source_table,
      registry$source_table
    )
    if (identical(
      old_registry$manifest$normalized_sha256,
      registry$manifest$normalized_sha256
    )) {
      return(invisible(list(
        updated = FALSE,
        changes = changes,
        registry = old_registry
      )))
    }
  } else {
    changes <- tibble::tibble(
      change = c("added", "removed", "changed"),
      count = c(nrow(registry$source_table), 0L, 0L)
    )
  }

  dir.create(dirname(.path), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(
    pattern = ".acc-table-",
    tmpdir = dirname(.path),
    fileext = ".rds"
  )
  on.exit(if (file.exists(temporary)) unlink(temporary), add = TRUE)
  saveRDS(registry, temporary, version = 3L, compress = "xz")
  dbutilis_validate_accession_registry(readRDS(temporary))
  if (!file.rename(temporary, .path)) {
    stop("Failed to atomically replace accession registry: ", .path, call. = FALSE)
  }
  invisible(list(updated = TRUE, changes = changes, registry = registry))
}
