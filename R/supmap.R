#' Map while suppressing warnings and messages
#'
#' A legacy compatibility wrapper around [purrr::map()]. Parallel execution is
#' available by passing [purrr::in_parallel()] as `.f`; this package does not
#' create or reset mirai daemons.
#'
#' @param .x A vector or list.
#' @param .f A function accepted by [purrr::map()].
#' @param ... Additional arguments passed to `.f`.
#' @param .progress Passed unchanged to [purrr::map()].
#' @return A list with one result per element of `.x`.
#' @export
supmap <- function(.x, .f, ..., .progress = FALSE) {
  suppressMessages(suppressWarnings(
    purrr::map(.x = .x, .f = .f, ..., .progress = .progress)
  ))
}

supmap_dfr <- function(.x, .f, ..., .progress = FALSE) {
  suppressMessages(suppressWarnings(
    purrr::map(.x = .x, .f = .f, ..., .progress = .progress)
  )) |>
    purrr::list_rbind()
}

supmap_dfc <- function(.x, .f, ..., .progress = FALSE) {
  suppressMessages(suppressWarnings(
    purrr::map(.x = .x, .f = .f, ..., .progress = .progress)
  )) |>
    dplyr::bind_cols()
}
