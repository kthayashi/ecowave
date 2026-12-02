#' Modify default parameters
#'
#' @param x An object of class `ecowave_model` or `ecowave_kernel`.
#' @param ... Name-value pairs of parameters to modify.
#'
#' @details
#' `modify_params()` is a generic function with methods defined for the
#' following classes: `ecowave_model`, `ecowave_kernel`.
#'
#' @returns An object of class `ecowave_model` or `ecowave_kernel` for which
#'   default parameters have been modified. If no parameters are supplied in
#'   `...` or if `x` has no parameters, `x` is returned as supplied.
#'
#' @seealso
#' [params()]
#'
#' Population growth models: [ecowave_models], [ecowave_model()]
#'
#' Dispersal kernels: [ecowave_kernels], [ecowave_kernel()]
#'
#' @export
#'
#' @inherit params examples
modify_params <- function(x, ...) {
  UseMethod("modify_params")
}

#' @rdname modify_params
#' @export
#' @noRd
modify_params.ecowave_model <- function(x, ...) {
  x <- .modify_params(x, ...)
  validate_ecowave_model(x)
}

#' @rdname modify_params
#' @export
#' @noRd
modify_params.ecowave_kernel <- function(x, ...) {
  x <- .modify_params(x, ...)
  validate_ecowave_kernel(x)
}

#' Modify default parameters without class validation
#'
#' @inheritParams modify_params
#'
#' @returns An (unvalidated) object of class `ecowave_model` or
#'   `ecowave_kernel` for which default parameters have been modified.
#' @noRd
.modify_params <- function(x, ...) {
  params <- attr(x, "params")
  new_params <- list(...)

  if (length(params) > 0 & length(new_params) > 0) {
    checkmate::assert_list(new_params, types = "numeric", names = "unique")

    checkmate::assert_names(
      names(new_params),
      type = "unique",
      subset.of = names(params)
    )

    attr(x, "params") <- utils::modifyList(params, new_params)
  }

  x
}
