#' Modify parameters values of models and kernels
#'
#' @param x An object of class `ecowave_model` or `ecowave_kernel`.
#' @param ... Name-value pairs of parameters to modify.
#'
#' @details
#' `modify_params()` is a generic function with methods defined for classes
#' `ecowave_model` and `ecowave_kernel`.
#'
#' @returns
#' An object of class `ecowave_model` or `ecowave_kernel` for which default
#' parameters have been modified. If no parameters are supplied in `...`, `x` is
#' returned as supplied.
#'
#' @export
#'
#' @seealso [params()], [ecowave_model()], [ecowave_kernel()]
#'
#' @inherit params examples
modify_params <- function(x, ...) {
  UseMethod("modify_params")
}

#' @rdname modify_params
#' @export
#' @noRd
modify_params.ecowave_model <- function(x, ...) {
  checkmate::assert_list(list(...), names = "strict")
  params(x) <- utils::modifyList(params(x), list(...))
  x
}

#' @rdname modify_params
#' @export
#' @noRd
modify_params.ecowave_kernel <- function(x, ...) {
  checkmate::assert_list(list(...), names = "strict")
  params(x) <- utils::modifyList(params(x), list(...))
  x
}
