#' Extract or replace parameter values of models and kernels
#'
#' @param x An object of class `ecowave_model` or `ecowave_kernel`.
#' @param value A named list of parameter values.
#'
#' @details
#' `params()` is a generic function with methods defined for classes
#' `ecowave_model` and `ecowave_kernel`.
#'
#' @returns A named list of parameter values.
#' @export
#'
#' @seealso
#' [modify_params()]
#'
#' [ecowave_model()], [ecowave_models]
#'
#' [ecowave_kernel()], [ecowave_kernels]
#'
#' @examples
#' # Get default parameter values for a model
#' m <- beverton_holt(1)
#' params(m)
#'
#' # Modify default parameter values for a model
#' params(m) <- list(lambda = 2, alpha = 0.2)
#' params(m)$lambda <- 1.25
#' params(m)[["alpha"]] <- 0.1
#'
#' # or equivalently
#' m <- modify_params(m, list(lambda = 2, alpha = 0.2))
#' m <- modify_params(m, lambda = 1.25, alpha = 0.1)
params <- function(x) {
  UseMethod("params")
}

#' @rdname params
#' @export
`params<-` <- function(x, value) {
  UseMethod("params<-")
}

#' @export
#' @noRd
`params$<-` <- function(x, name, value) {
  UseMethod("params$<-")
}

#' @export
#' @noRd
`params[<-` <- function(x, i, value) {
  UseMethod("params[<-")
}

#' @export
#' @noRd
`params[[<-` <- function(x, i, value) {
  UseMethod("params[[<-")
}

#' @export
#' @noRd
params.ecowave_model <- function(x) {
  x[["params"]]
}

#' @export
#' @noRd
`params<-.ecowave_model` <- function(x, value) {
  x[["params"]] <- as.list(value)
  x
}

#' @export
#' @noRd
`params$<-.ecowave_model` <- function(x, name, value) {
  x[["params"]][[name]] <- value
  x
}

#' @export
#' @noRd
`params[<-.ecowave_model` <- function(x, i, value) {
  x[["params"]][i] <- value
  x
}

#' @export
#' @noRd
`params[[<-.ecowave_model` <- function(x, i, value) {
  x[["params"]][[i]] <- value
  x
}

#' @export
#' @noRd
params.ecowave_kernel <- function(x) {
  x[["params"]]
}

#' @export
#' @noRd
`params<-.ecowave_kernel` <- function(x, value) {
  x[["params"]] <- as.list(value)
  x
}

#' @export
#' @noRd
`params$<-.ecowave_kernel` <- function(x, name, value) {
  x[["params"]][[name]] <- value
  x
}

#' @export
#' @noRd
`params[<-.ecowave_kernel` <- function(x, i, value) {
  x[["params"]][i] <- value
  x
}

#' @export
#' @noRd
`params[[<-.ecowave_kernel` <- function(x, i, value) {
  x[["params"]][[i]] <- value
  x
}
