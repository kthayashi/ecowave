#' Prepend spaces to a character string
#'
#' @param x A character string.
#' @param w The target number (width) of characters.
#'
#' @returns
#' A character string with spaces prepended to `x` to achieve the target number
#' of characters.
#'
#' @noRd
prespace <- function(x, w) {
  n <- w - nchar(x)
  paste0(strrep(" ", n), x)
}

#' Truncate a character string
#'
#' @inheritParams prespace
#'
#' @returns
#' A character string where `x` is truncated with `...` to achieve the target
#' number of characters (if needed).
#'
#' @noRd
strtrunc <- function(x, w) {
  if (nchar(x) <= w) {
    return(x)
  }

  x <- strtrim(x, w - 3)
  paste(x, "...", sep = "")
}

#' Recycle indices within a maximum index
#'
#' @param x A numeric vector.
#' @param m The maximum index.
#'
#' @returns A numeric vector with all elements in `seq(1, m)`.
#' @noRd
reindex <- function(x, m) {
  checkmate::assert_numeric(x, lower = 1)
  checkmate::assert_integerish(m, lower = 1, any.missing = FALSE, len = 1)
  floor((x - 1) %% m) + 1
}
