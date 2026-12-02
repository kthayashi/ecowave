#' Compute dispersal probabilities
#'
#' @param x A numeric vector of distances.
#' @param kernel An object of class `ecowave_kernel`.
#' @param params An optional named list of parameter values.
#' @param abs Logical: take the absolute values of `x`?
#' @param std Logical: standardize the results to sum to one?
#'
#' @returns A numeric vector of dispersal probabilities discretized over `x`.
#' @export
#'
#' @seealso [ecowave_kernel()], [ecowave_kernels]
#'
#' @examples
#' # Dispersal kernel with default parameters
#' dispersal(seq(-5, 5, by = 0.1), kernel = normal())
#'
#' # Dispersal kernel with custom parameters
#' dispersal(
#'   seq(-5, 5, by = 0.1),
#'   kernel = normal(),
#'   params = list(sigma = 0.5)
#' )
dispersal <- function(x, kernel, params = NULL, abs = TRUE, std = TRUE) {
  # kernel must be an object of class ecowave_kernel
  checkmate::assert_class(kernel, classes = "ecowave_kernel")

  # params must be a list
  params <- params %||% list()
  checkmate::assert_list(params)

  # abs must be logical of length 1
  checkmate::assert_logical(abs, any.missing = FALSE, len = 1)

  # std must be logical of length 1
  checkmate::assert_logical(std, any.missing = FALSE, len = 1)

  # x must be a non-empty numeric vector
  checkmate::assert_numeric(x, min.len = 1)

  # Modify parameters as supplied
  kernel <- modify_params(kernel, val = params)

  # Take absolute values of x if specified
  if (abs) {
    x <- abs(x)
  }

  # Compute dispersal probabilities
  x_list <- list(x)
  names(x_list) <- names(kernel$expr)
  k <- eval(kernel$expr[[1]], c(x_list, params(kernel)))

  # Standardize results if specified
  if (std) {
    k <- k / sum(k)
  }

  k
}
