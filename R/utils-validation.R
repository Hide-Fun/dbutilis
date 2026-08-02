dbutilis_resolve_path <- function(path) {
  if (length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("Database path must be one non-empty string.", call. = FALSE)
  }
  resolved <- if (fs::is_absolute_path(path)) path else here::here(path)
  if (!file.exists(resolved) && !dir.exists(resolved)) {
    stop("Database path does not exist: ", resolved, call. = FALSE)
  }
  resolved
}

dbutilis_snapshot_path <- function(path, snapshot, label) {
  resolved <- dbutilis_resolve_path(path)
  snapshot_digits <- gsub("[^0-9]", "", snapshot)
  path_digits <- gsub("[^0-9]", "", basename(resolved))
  if (nchar(snapshot_digits) != 8L || !grepl(snapshot_digits, path_digits, fixed = TRUE)) {
    stop(
      label, " path does not contain requested snapshot `", snapshot, "`: ",
      basename(resolved),
      call. = FALSE
    )
  }
  resolved
}

dbutilis_require_columns <- function(x, required, label) {
  available <- if (is.character(x)) x else names(x)
  missing_columns <- setdiff(required, available)
  if (length(missing_columns)) {
    stop(
      label, " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

