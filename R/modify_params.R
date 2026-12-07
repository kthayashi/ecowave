#' Modify parameter values of models and kernels
#'
#' @param x An object of class `ecowave_model` or `ecowave_kernel`.
#' @param val A named list of parameter values to modify in `x`.
#' @param ... Name-value pairs of parameters to modify in `x`.
#'
#' @details
#' `modify_params()` is a generic function with methods defined for classes
#' `ecowave_model` and `ecowave_kernel`.
#'
#' @returns
#' An object of class `ecowave_model` or `ecowave_kernel` for which default
#' parameter values have been modified as supplied. If no parameter values are
#' supplied, `x` is returned unmodified.
#'
#' @export
#'
#' @seealso
#' [params()]
#'
#' [ecowave_model()], [ecowave_models]
#'
#' [ecowave_kernel()], [ecowave_kernels]
#'
#' @inherit params examples
modify_params <- function(x, val = NULL, ...) {
  UseMethod("modify_params")
}

#' @noRd
.modify_params <- function(x, val = NULL, ...) {
  val <- val %||% list()
  checkmate::assert_list(val, names = "strict")
  checkmate::assert_list(list(...), names = "strict")
  params(x) <- utils::modifyList(params(x), c(val, list(...)))
  x
}

#' @export
#' @noRd
modify_params.ecowave_model <- function(x, val = NULL, ...) {
  .modify_params(x, val = val, ...)
}

#' @export
#' @noRd
modify_params.ecowave_kernel <- function(x, val = NULL, ...) {
  .modify_params(x, val = val, ...)
}
