#' Prepend spaces to a character string
#'
#' @param x A character string.
#' @param target The target number of characters.
#'
#' @returns
#' A character string with spaces prepended to `x` to achieve the target number
#' of characters.
#'
#' @noRd
prespace <- function(x, target) {
  n <- target - nchar(x)
  paste0(strrep(" ", n), x)
}
