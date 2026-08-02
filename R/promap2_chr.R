#' Map two inputs using purrr's progress and parallel APIs
#'
#' A compatibility wrapper around [purrr::map2_chr()]. Progress is delegated
#' to purrr's `.progress` argument. To opt into mirai-backed parallel
#' execution, pass a fresh function wrapped by [purrr::in_parallel()] as `.f`
#' and let the caller configure [mirai::daemons()].
#'
#' @param .x First vector or list.
#' @param .y Second vector or list.
#' @param .f A function accepted by [purrr::map2_chr()], including a fresh
#'   function wrapped by [purrr::in_parallel()].
#' @param ... Additional arguments passed to `.f`.
#' @param .progress Passed unchanged to [purrr::map2_chr()]. Use `TRUE`, a
#'   short name, or a purrr progress-bar configuration list.
#' @return A character vector with one result per paired element.
#' @export
promap2_chr <- function(.x, .y, .f, ..., .progress = TRUE) {
  purrr::map2_chr(.x, .y, .f, ..., .progress = .progress)
}
