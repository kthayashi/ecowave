#' Access and replace default parameters
#'
#' @param x An object of class `ecowave_model` or `ecowave_kernel`.
#' @param value A named list of parameter values. Alternatively, a list or
#'   vector when replacing a subset of `params(x)`.
#'
#' @details
#' `params()` is a generic function with methods defined for the following
#' classes: `ecowave_model`, `ecowave_kernel`.
#'
#' @returns A named list of parameter values.
#'
#' @seealso
#' [modify_params()]
#'
#' Population growth models: [ecowave_models], [ecowave_model()]
#'
#' Dispersal kernels: [ecowave_kernels], [ecowave_kernel()]
#'
#' @export
#'
#' @examples
#' # Get default parameters for a model
#' params(beverton_holt(1))
#'
#' # Modify default parameters for a model
#' beverton_holt_1sp <- beverton_holt(1)
#' params(beverton_holt_1sp)["lambda"] <- 2
#'
#' # or equivalently:
#' beverton_holt_1sp <- modify_params(beverton_holt(1), lambda = 2)
params <- function(x) {
  UseMethod("params")
}

#' @rdname params
#' @export
`params<-` <- function(x, value) {
  UseMethod("params<-")
}

#' @rdname params
#' @export
#' @noRd
`params[<-` <- function(x, i, value) {
  UseMethod("params[<-")
}

#' @rdname params
#' @export
#' @noRd
`params[[<-` <- function(x, i, value) {
  UseMethod("params[[<-")
}

#' @rdname params
#' @export
#' @noRd
params.ecowave_model <- function(x) {
  attr(x, "params")
}

#' @rdname params
#' @export
#' @noRd
`params<-.ecowave_model` <- function(x, value) {
  attr(x, "params") <- as.list(value)
  validate_ecowave_model(x)
}

#' @rdname params
#' @export
#' @noRd
`params[<-.ecowave_model` <- function(x, i, value) {
  attr(x, "params")[i] <- value
  validate_ecowave_model(x)
}

#' @rdname params
#' @export
#' @noRd
`params[[<-.ecowave_model` <- function(x, i, value) {
  attr(x, "params")[[i]] <- value
  validate_ecowave_model(x)
}

#' @rdname params
#' @export
#' @noRd
params.ecowave_kernel <- function(x) {
  attr(x, "params")
}

#' @rdname params
#' @export
#' @noRd
`params<-.ecowave_kernel` <- function(x, value) {
  attr(x, "params") <- as.list(value)
  validate_ecowave_kernel(x)
}

#' @rdname params
#' @export
#' @noRd
`params[<-.ecowave_kernel` <- function(x, i, value) {
  attr(x, "params")[i] <- value
  validate_ecowave_kernel(x)
}

#' @rdname params
#' @export
#' @noRd
`params[[<-.ecowave_kernel` <- function(x, i, value) {
  attr(x, "params")[[i]] <- value
  validate_ecowave_kernel(x)
}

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
