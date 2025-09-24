#' Access and modify parameters of `ecowave_*` objects
#'
#' @param x An object of class `ecowave_model` or `ecowave_kernel`.
#' @param ... Optional name-value pairs of parameters to modify.
#'
#' @returns A named list of (optionally modified) default parameter values.
#' @export
#'
#' @examples
#' # Get default (or 'null') parameter values
#' params(beverton_holt())
#'
#' # Modify a subset of parameter values
#' my_params <- params(beverton_holt(), lambda1 = 1.25, alpha11 = 0.1)
params <- function(x, ...) {
  checkmate::check_multi_class(
    x,
    classes = c("ecowave_model", "ecowave_kernel")
  )

  new_params <- list(...)
  checkmate::assert_list(new_params, types = "numeric")

  default_params <- attr(x, "params")
  if (length(new_params) > 0) {
    checkmate::assert_names(
      names(new_params),
      type = "unique",
      subset.of = names(default_params)
    )
  }

  if (length(default_params) == 0) {
    default_params
  } else {
    utils::modifyList(default_params, new_params)
  }
}
