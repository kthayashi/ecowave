#' Compute population growth
#'
#' @param N Population density.
#'   * For single-species models: a numeric vector.
#'   * For two-species models: a named list whose elements are numeric vectors
#'     for species 1 (`N1`) and species 2 (`N2`), respectively.
#' @param model An object of class `ecowave_model`.
#' @param params A named list of parameter values. If `NULL` (the default),
#'   default parameters given by `params(model)` are used.
#'
#' @returns Population density after implementing population growth for a single
#'   time step, returned in the same format as supplied to `N`.
#' @seealso Population growth models: [ecowave_models], [ecowave_model()]
#' @export
#'
#' @examples
#' # Single-species model with default parameters
#' N <- 1
#' growth(N, model = beverton_holt(1))
#'
#' # Single-species model with custom parameters
#' N <- 1
#' params <- list(lambda = 2, alpha = 0.2)
#' growth(N, model = beverton_holt(1), params = params)
#'
#' # Two-species model with default parameters
#' N <- list(N1 = 1, N2 = 1)
#' growth(N, model = beverton_holt(2))
#'
#' # Two-species model with custom parameters
#' N <- list(N1 = 1, N2 = 1)
#' params <- list(
#'   lambda1 = 2, alpha11 = 0.2, alpha12 = 0.2,
#'   lambda2 = 2, alpha21 = 0.1, alpha22 = 0.4
#' )
#' growth(N, model = beverton_holt(2), params = params)
growth <- function(N, model, params = NULL) {
  checkmate::assert_class(model, classes = "ecowave_model")

  n_sp <- attr(model, "n_sp")

  if (n_sp == 1) {
    checkmate::assert_numeric(N)

    len_N <- length(N)
    N <- list(N = N)
  } else {
    checkmate::assert_list(N, types = "numeric", names = "unique")

    checkmate::assert_names(
      names(N),
      type = "unique",
      identical.to = c("N1", "N2")
    )

    len_N <- unlist(lapply(N, length), use.names = FALSE)
    checkmate::assert_true(len_N[1] == len_N[2])
  }

  if (!is.null(params)) {
    checkmate::assert_list(
      params,
      types = "numeric",
      len = length(params(model)),
      names = "unique"
    )

    params(model) <- params
  }

  params <- params(model)
  len_params <- unlist(lapply(params, length), use.names = FALSE)
  checkmate::assert_true(all(len_params %in% c(1, len_N[1])))

  g <- lapply(model, \(x) eval(x, c(N, params)))

  if (n_sp == 1) {
    unlist(g, use.names = FALSE)
  } else {
    g
  }
}
