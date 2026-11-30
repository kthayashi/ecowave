#' Create a population growth model
#'
#' @param exprs A named list of unevaluated expressions that define the model.
#' @param params An optional named list of default parameter values.
#' @param name An optional name for the model.
#'
#' @returns An object of class `ecowave_model`.
#' @seealso [ecowave_models]
#' @export
#'
#' @examples
#' # Geometric growth model
#' geometric <- ecowave_model(
#'   N = lambda * N,
#'   params = list(lambda = 1.25),
#'   n_sp = 1
#' )
#'
#' # or equivalently:
#' geometric <- ecowave_model_1sp(
#'   N = lambda * N,
#'   params = list(lambda = 1.25)
#' )
#'
#' # Generalized Beverton-Holt model
#' beverton_holt_generalized <- ecowave_model(
#'   N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2)^theta1,
#'   N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2)^theta2,
#'   params = list(
#'     lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095, theta1 = 2,
#'     lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1, theta2 = 2
#'   ),
#'   n_sp = 2
#' )
#'
#' # or equivalently:
#' beverton_holt_generalized <- ecowave_model_2sp(
#'   N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2)^theta1,
#'   N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2)^theta2,
#'   params = list(
#'     lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095, theta1 = 2,
#'     lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1, theta2 = 2
#'   )
#' )
ecowave_model <- function(exprs, params = NULL, name = NULL) {
  params <- params %||% list()
  name <- name %||% character()
  x <- new_ecowave_model(exprs, params = params, name = name)
  validate_ecowave_model(x)
}

#' Construct an object of class `ecowave_model`
#'
#' @inheritParams ecowave_model
#'
#' @returns An object of class `ecowave_model`.
#' @noRd
new_ecowave_model <- function(exprs = list(),
                              params = list(),
                              name = character()) {
  checkmate::assert_list(exprs)
  checkmate::assert_list(params)
  checkmate::assert_character(name)

  structure(
    list(
      exprs = exprs,
      params = params,
      name = name
    ),
    class = c("ecowave_model", "list")
  )
}

#' Validate an object of class `ecowave_model`
#'
#' @param x An object of class `ecowave_model`.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_model <- function(x) {
  # exprs must be a non-empty list of calls/names with unique names
  exprs <- x$exprs
  checkmate::assert_list(
    exprs,
    types = c("call", "name"),
    min.len = 1,
    names = "strict"
  )

  # All state variables (LHS) must be present in the RHS of exprs
  vars <- unlist(lapply(exprs, all.vars))
  checkmate::assert_subset(names(exprs), vars)

  # params must be a list of numeric elements with unique names
  params <- x$params
  checkmate::assert_list(params, types = "numeric", names = "strict")

  # params must not include state variables
  checkmate::assert_disjunct(names(params), names(exprs))

  # params must include only non-state variables present in exprs
  ns_vars <- vars[!(vars %in% names(exprs))]
  checkmate::assert_subset(names(params), ns_vars)

  # All elements of params must have one or the same number of element(s)
  # All elements of params must also not be empty
  if (length(params) > 0) {
    checkmate::assert_true({
      len_params <- sapply(params, length)
      all(len_params %in% c(1, max(1, len_params)))
    })
  }

  # name must be a character string
  name <- x$name
  if (length(name) > 0) {
    checkmate::assert_string(name)
  }

  x
}

#' Print method for class `ecowave_model`
#'
#' @param x An object of class `ecowave_model`.
#' @param ... Other potential arguments.
#'
#' @seealso [ecowave_models], [ecowave_model()]
#' @export
print.ecowave_model <- function(x, ...) {
  exprs <- x$exprs
  if (length(exprs) == 0) {
    return(NextMethod())
  }

  cat(paste(names(exprs), "=", sapply(exprs, deparse1), collapse = "\n"))
  cat("\n")

  invisible(x)
}
