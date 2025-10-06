#' Compute dispersal probabilities
#'
#' @param distances A numeric vector of distances over which to compute
#'   dispersal probabilities.
#' @param kernel An object of class `ecowave_kernel`.
#' @param params A named list of parameter values. If `NULL` (the default),
#'   default parameters given by `params(kernel)` are used.
#' @param standardize Logical: whether to standardize the dispersal kernel to
#'   sum to one. Default is `TRUE`.
#'
#' @returns A numeric vector representing a discretized dispersal kernel over
#'   `distances`.
#' @seealso [ecowave_kernels], [ecowave_kernel()]
#' @export
#'
#' @examples
#' # Dispersal kernel with default parameters
#' distances <- seq(-5, 5, by = 0.1)
#' k <- dispersal(distances, kernel = normal())
#' plot(distances, k, type = "b")
#'
#' # Dispersal kernel with custom parameters
#' distances <- seq(-5, 5, by = 0.1)
#' params <- list(sd = 0.5)
#' k <- dispersal(distances, kernel = normal(), params = params)
#' plot(distances, k, type = "b")
#'
#' # Alternatively, compute probability densities for the kernel
#' distances <- seq(-5, 5, by = 0.1)
#' params <- list(sd = 0.5)
#' d <- dispersal(
#'   distances,
#'   kernel = normal(),
#'   params = params,
#'   standardize = FALSE
#' )
#' plot(distances, d, type = "b")
dispersal <- function(distances, kernel, params = NULL, standardize = TRUE) {
  checkmate::assert_class(kernel, classes = "ecowave_kernel")
  checkmate::assert_numeric(distances)
  checkmate::assert_logical(standardize, len = 1)

  if (!is.null(params)) {
    checkmate::assert_list(
      params,
      types = "numeric",
      len = length(params(kernel)),
      names = "unique"
    )

    params(kernel) <- params
  }

  params <- params(kernel)

  k <- eval(kernel, c(list(x = distances), params))

  if (standardize) {
    k / sum(k)
  } else {
    k
  }
}
