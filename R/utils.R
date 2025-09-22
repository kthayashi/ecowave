#' `lapply()` with invisible return value
#'
#' @param ... Potential arguments passed to [lapply()].
#'
#' @returns See [lapply()].
#' @noRd
ilapply <- function(...) {
  invisible(lapply(...))
}
