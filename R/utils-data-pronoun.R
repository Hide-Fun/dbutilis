#' @name dbutilis-data-mask
#' @noRd
#' @importFrom rlang .data
NULL

# `gbseq` is injected into the isolated function environment by
# purrr::in_parallel(); it is not a package-global value at runtime.
utils::globalVariables("gbseq")
