#' Compute population growth
#'
#' @param x A named list of population densities at time \eqn{t}.
#' @param model An object of class `ecowave_model`.
#' @param params An optional named list of parameter values.
#'
#' @returns A named list of population densities at time \eqn{t + 1}.
#' @export
#'
#' @seealso [ecowave_model()], [ecowave_models]
#'
#' @examples
#' # One-species model with default parameters
#' growth(list(N = 1), model = beverton_holt(1))
#'
#' # One-species model with custom parameters
#' growth(
#'   list(N = 1),
#'   model = beverton_holt(1),
#'   params = list(lambda = 2, alpha = 0.2)
#' )
#'
#' # Two-species model with default parameters
#' growth(list(N1 = 1, N2 = 1), model = beverton_holt(2))
#'
#' # Two-species model with custom parameters
#' growth(
#'   list(N1 = 1, N2 = 1),
#'   model = beverton_holt(2),
#'   params = list(
#'     lambda1 = 2, alpha11 = 0.2, alpha12 = 0.2,
#'     lambda2 = 2, alpha21 = 0.1, alpha22 = 0.4
#'   )
#' )
growth <- function(x, model, params = NULL) {
  # model must be an object of class ecowave_model
  checkmate::assert_class(model, classes = "ecowave_model")

  # params must be a list
  params <- params %||% list()
  checkmate::assert_list(params)

  # x must be a named list of numeric elements
  # x must also have the same length as exprs
  checkmate::assert_list(
    x,
    types = "numeric",
    len = length(model$exprs),
    names = "strict"
  )

  # Names of x must match those of exprs
  checkmate::assert_permutation(names(x), names(model$exprs), na.ok = FALSE)

  # All elements of x must have one or the same number of elements
  # All elements of x must also not be empty
  checkmate::assert_true({
    len_x <- sapply(x, length)
    all(len_x %in% c(1, max(1, len_x)))
  })

  # Modify parameters as supplied
  model <- modify_params(model, val = params)

  # Compute population growth
  g <- lapply(model$exprs, \(e) eval(e, c(x, params(model))))

  # Order output to match input
  g <- g[names(x)]

  g
}
