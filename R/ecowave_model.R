#' Create a population growth model
#'
#' @param exprs A named list of unevaluated expressions.
#' @param params An optional named list of default parameter values.
#' @param name An optional name for the model.
#'
#' @returns An object of class `ecowave_model`.
#' @export
#'
#' @seealso [ecowave_models]
#'
#' @examples
#' # Geometric growth model
#' geometric <- ecowave_model(
#'   alist(N = lambda * N),
#'   params = list(lambda = 1.25),
#'   name = "Geometric"
#' )
#'
#' # Beverton-Holt model (alternative parameterization)
#' beverton_holt_alt <- ecowave_model(
#'   alist(
#'     N1 = lambda1 * N1 / (1 + beta1 * (N1 + alpha1 * N2)),
#'     N2 = lambda2 * N2 / (1 + beta2 * (alpha2 * N1 + N2))
#'   ),
#'   params = list(
#'     lambda1 = 1.25, beta1 = 0.1, alpha1 = 0.95,
#'     lambda2 = 1.25, beta2 = 0.1, alpha2 = 1.05
#'   ),
#'   name = "Alternative Beverton-Holt"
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
  # exprs must be a non-empty named list of calls/names
  exprs <- x$exprs
  checkmate::assert_list(
    exprs,
    types = c("call", "name"),
    min.len = 1,
    names = "strict"
  )

  # All state variables (LHS) must be present in the RHS of exprs
  vars <- unique(unlist(lapply(exprs, all.vars)))
  checkmate::assert_subset(names(exprs), vars)

  # Non-state variables in exprs must not include reserved variables
  ns_vars <- vars[!(vars %in% names(exprs))]
  checkmate::assert_disjunct(ns_vars, reserved_vars())

  # params must be a named list of numeric elements
  params <- x$params
  checkmate::assert_list(params, types = "numeric", names = "strict")

  # params must not include state variables
  checkmate::assert_disjunct(names(params), names(exprs))

  # params must not include reserved constants
  checkmate::assert_disjunct(names(params), reserved_consts())

  # params must include only non-state variables in exprs
  checkmate::assert_subset(names(params), ns_vars)

  # If supplied:
  # All elements of params must have one or the same number of element(s)
  # All elements of params must also not be empty
  if (length(params) > 0) {
    checkmate::assert_true({
      len_params <- sapply(params, length)
      all(len_params %in% c(1, max(1, len_params)))
    })
  }

  # If supplied, name must be a character string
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
#' @export
#' @noRd
print.ecowave_model <- function(x, ...) {
  exprs <- x$exprs
  if (length(exprs) == 0) {
    return(NextMethod())
  }

  lhs <- paste0(names(exprs), "[t + 1]")
  env <- sapply(names(exprs), \(x) str2lang(paste0(x, "[t]")))
  rhs <- sapply(exprs, \(x) deparse1(do.call(substitute, list(x, env))))

  cat(paste(lhs, "=", rhs, collapse = "\n"))
  cat("\n")

  invisible(x)
}

#' Replacement methods for class `ecowave_model`
#'
#' @param x An object of class `ecowave_model`.
#'
#' @export
#' @noRd
`$<-.ecowave_model` <- function(x, name, value) {
  x <- NextMethod()
  validate_ecowave_model(x)
}

#' @export
#' @noRd
`[<-.ecowave_model` <- function(x, i, value) {
  x <- NextMethod()
  validate_ecowave_model(x)
}

#' @export
#' @noRd
`[[<-.ecowave_model` <- function(x, i, value) {
  x <- NextMethod()
  validate_ecowave_model(x)
}

#' Is an object an `ecowave_model`?
#'
#' @param x An \R object.
#'
#' @returns `TRUE` or `FALSE`.
#' @export
#'
#' @seealso [ecowave_model()], [ecowave_models]
#'
#' @examples
#' is.ecowave_model(beverton_holt(1))
#' is.ecowave_model(normal())
is.ecowave_model <- function(x) {
  inherits(x, "ecowave_model")
}
