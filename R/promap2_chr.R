#' Map two inputs to character values with a progress bar
#'
#' Uses the public purrr API so the implementation remains compatible across
#' purrr releases.
#'
#' @param .x First vector or list.
#' @param .y Second vector or list.
#' @param .f A function or formula accepted by [purrr::as_mapper()].
#' @param ... Additional arguments passed to `.f`.
#' @return A character vector with one result per paired element.
#' @export
promap2_chr <- function(.x, .y, .f, ...) {
  progressr::with_progress({
    .f <- purrr::as_mapper(.f)
    p <- progressr::progressor(steps = length(.x))
    every_n <- if (length(.x) > 5000L) 50L else 1L
    completed <- 0L
    reported <- 0L
    new_f <- function(...) {
      result <- .f(...)
      completed <<- completed + 1L
      if (completed %% every_n == 0L || completed == length(.x)) {
        p(amount = completed - reported)
        reported <<- completed
      }
      result
    }
    purrr::map2_chr(.x, .y, new_f, ...)
  })
}
