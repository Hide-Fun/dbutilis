#' Retrieve GenBank metadata as resumable XML batches
#'
#' Download nucleotide GenBank XML in deterministic batches. Successful files
#' are reused on later runs, failed batches remain explicit in a status
#' manifest, and each download is atomically promoted only after a complete
#' `GBSet` document is observed.
#'
#' @param .acc Accession identifiers.
#' @param .dest_dir Destination directory.
#' @param .n_max Maximum accessions per batch.
#' @param .sleep Delay after each request. Use a value consistent with NCBI
#'   rate limits and whether an API key is configured.
#' @param .try_max Number of retries after the initial attempt.
#' @param .resume Reuse valid successful batch files.
#' @param .manifest_path Optional status TSV path.
#' @param .api_key Optional NCBI API key. It is never written to the manifest.
#' @param .email Optional contact email sent to NCBI.
#' @param .tool NCBI tool identifier.
#' @param .timeout Request timeout in seconds.
#'
#' @return A tibble with one row per batch. Legacy columns `result`,
#'   `use_urls`, and `path_list` are retained for compatibility.
#' @export
db_get_meta <- function(
    .acc,
    .dest_dir,
    .n_max = 150,
    .sleep = 0.34,
    .try_max = 3,
    .resume = TRUE,
    .manifest_path = NULL,
    .api_key = Sys.getenv("NCBI_API_KEY", unset = ""),
    .email = Sys.getenv("NCBI_EMAIL", unset = ""),
    .tool = "dbutilis",
    .timeout = 120) {
  accessions <- unique(trimws(as.character(.acc)))
  accessions <- accessions[!is.na(accessions) & nzchar(accessions)]
  if (length(.n_max) != 1L || is.na(.n_max) || .n_max < 1) {
    stop("`.n_max` must be a positive integer.", call. = FALSE)
  }
  if (length(.try_max) != 1L || is.na(.try_max) || .try_max < 0) {
    stop("`.try_max` must be a non-negative integer.", call. = FALSE)
  }
  if (length(.sleep) != 1L || is.na(.sleep) || .sleep < 0) {
    stop("`.sleep` must be a non-negative number.", call. = FALSE)
  }

  dest_dir <- if (fs::is_absolute_path(.dest_dir)) .dest_dir else here::here(.dest_dir)
  fs::dir_create(dest_dir)
  manifest_path <- .manifest_path %||% file.path(dest_dir, "metadata_status.tsv")
  manifest_path <- if (fs::is_absolute_path(manifest_path)) manifest_path else here::here(manifest_path)

  empty_result <- tibble::tibble(
    batch = integer(), accession_count = integer(), status = character(),
    attempts = integer(), path = character(), error = character(),
    accession_ids = character(), returned_count = integer(),
    missing_accessions = character(),
    result = character(), use_urls = character(), path_list = character()
  )
  if (!length(accessions)) {
    dbutilis_write_status(empty_result, manifest_path)
    return(empty_result)
  }

  batches <- split(accessions, ceiling(seq_along(accessions) / as.integer(.n_max)))
  rows <- vector("list", length(batches))
  for (i in seq_along(batches)) {
    destination <- file.path(dest_dir, sprintf("%06d.xml", i))
    ids <- paste(batches[[i]], collapse = ",")
    query <- list(
      db = "nucleotide", id = ids, rettype = "gb", retmode = "xml",
      tool = .tool
    )
    if (nzchar(.email)) query$email <- .email
    if (nzchar(.api_key)) query$api_key <- .api_key
    encoded <- vapply(
      names(query),
      function(name) paste0(
        utils::URLencode(name, reserved = TRUE), "=",
        utils::URLencode(as.character(query[[name]]), reserved = TRUE)
      ),
      character(1)
    )
    url <- paste0(
      "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi?",
      paste(encoded, collapse = "&")
    )
    safe_url <- sub("api_key=[^&]+", "api_key=REDACTED", url)

    if (isTRUE(.resume) && dbutilis_complete_gbxml(destination)) {
      validation <- dbutilis_validate_gbxml(destination, batches[[i]])
      resume_status <- if (length(validation$missing)) "partial" else "succeed"
      rows[[i]] <- dbutilis_meta_status_row(
        i, batches[[i]], resume_status, 0L, destination,
        if (length(validation$missing)) "Complete XML is missing requested accessions" else NA_character_,
        safe_url, validation$returned, validation$missing
      )
      next
    }

    max_attempts <- as.integer(.try_max) + 1L
    status <- "fault"
    last_error <- NA_character_
    attempts <- 0L
    for (attempt in seq_len(max_attempts)) {
      attempts <- attempt
      temporary <- paste0(destination, ".part")
      if (file.exists(temporary)) unlink(temporary)
      response <- tryCatch(
        dbutilis_fetch_ncbi_batch(url, temporary, .timeout),
        error = function(e) e
      )

      if (inherits(response, "error")) {
        last_error <- conditionMessage(response)
      } else if (!response$status_code %in% 200:299) {
        last_error <- paste0("HTTP ", response$status_code)
      } else if (!dbutilis_complete_gbxml(temporary)) {
        last_error <- "Incomplete or invalid GBSet XML"
      } else {
        validation <- dbutilis_validate_gbxml(temporary, batches[[i]])
        if (length(validation$missing) && attempt < max_attempts) {
          last_error <- paste0(
            "Complete XML is missing ", length(validation$missing),
            " requested accession(s)"
          )
        } else if (!file.rename(temporary, destination)) {
          last_error <- "Failed to atomically promote downloaded XML"
        } else {
          status <- if (length(validation$missing)) "partial" else "succeed"
          last_error <- if (length(validation$missing)) {
            "Complete XML is missing requested accessions"
          } else {
            NA_character_
          }
          break
        }
      }

      if (file.exists(temporary)) unlink(temporary)
      if (attempt < max_attempts) {
        Sys.sleep(max(.sleep, min(60, 2^(attempt - 1L))))
      }
    }
    Sys.sleep(.sleep)
    if (file.exists(destination) && dbutilis_complete_gbxml(destination)) {
      final_validation <- dbutilis_validate_gbxml(destination, batches[[i]])
    } else {
      final_validation <- list(returned = character(), missing = batches[[i]])
    }
    rows[[i]] <- dbutilis_meta_status_row(
      i, batches[[i]], status, attempts, destination, last_error, safe_url,
      final_validation$returned, final_validation$missing
    )
    dbutilis_write_status(dplyr::bind_rows(rows[seq_len(i)]), manifest_path)
  }

  result <- dplyr::bind_rows(rows)
  dbutilis_write_status(result, manifest_path)
  if (all(result$status == "succeed")) {
    cat(cli::col_br_blue(cli::style_bold("All metadata batches were retrieved successfully.\n")))
  }
  result
}

dbutilis_fetch_ncbi_batch <- function(url, destination, timeout) {
  handle <- curl::new_handle(
    timeout = timeout,
    useragent = "dbutilis/0.1 (NCBI E-utilities metadata retrieval)"
  )
  curl::curl_fetch_disk(url, destination, handle = handle)
}

dbutilis_complete_gbxml <- function(path) {
  if (!file.exists(path)) return(FALSE)
  size <- file.info(path)$size
  if (is.na(size) || size < 16) return(FALSE)
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  seek(con, where = max(0, size - 4096), origin = "start")
  tail_text <- readChar(con, nchars = min(4096, size), useBytes = TRUE)
  grepl("</GBSet>[[:space:]]*$", tail_text)
}

dbutilis_validate_gbxml <- function(path, requested) {
  xml <- xml2::read_xml(path)
  returned <- unique(toupper(xml2::xml_text(
    xml2::xml_find_all(xml, ".//GBSeq_primary-accession")
  )))
  requested_base <- unique(toupper(sub("[.][0-9]+$", "", requested)))
  list(returned = returned, missing = setdiff(requested_base, returned))
}

dbutilis_meta_status_row <- function(
    batch, accessions, status, attempts, path, error, url,
    returned = character(), missing = character()) {
  tibble::tibble(
    batch = as.integer(batch),
    accession_count = as.integer(length(accessions)),
    status = status,
    attempts = as.integer(attempts),
    path = path,
    error = error,
    accession_ids = paste(accessions, collapse = ","),
    returned_count = as.integer(length(returned)),
    missing_accessions = paste(missing, collapse = ","),
    result = status,
    use_urls = url,
    path_list = path
  )
}

dbutilis_write_status <- function(data, path) {
  fs::dir_create(dirname(path))
  temporary <- paste0(path, ".part")
  readr::write_tsv(data, temporary, na = "")
  if (!file.rename(temporary, path)) {
    if (file.exists(temporary)) unlink(temporary)
    stop("Failed to atomically write metadata status manifest: ", path, call. = FALSE)
  }
  invisible(path)
}

`%||%` <- function(x, y) if (is.null(x)) y else x
