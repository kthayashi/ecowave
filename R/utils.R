#' Construct a list of model details
#'
#' @param model An object of class `ecowave_model`.
#' @param params A named list of parameter values or `NULL`.
#'
#' @returns A named list of model details.
#' @noRd
mlist <- function(model, params) {
  checkmate::assert_class(model, "ecowave_model", null.ok = TRUE)
  checkmate::assert_list(params, null.ok = TRUE)

  list(
    model = model,
    params = if (!is.null(model) & is.null(params)) params(model) else params,
    n_sp = attr(model, "n_sp"),
    id = attr(model, "id")
  )
}

#' Construct a list of kernel details
#'
#' @param kernel An object of class `ecowave_kernel`.
#' @inheritParams mlist
#'
#' @returns A named list of kernel details.
#' @noRd
klist <- function(kernel, params) {
  checkmate::assert_class(kernel, "ecowave_kernel", null.ok = TRUE)
  checkmate::assert_list(params, null.ok = TRUE)

  list(
    kernel = kernel,
    params = if (!is.null(kernel) & is.null(params)) params(kernel) else params,
    id = attr(kernel, "id")
  )
}

#' Prepend spaces to a character string
#'
#' @param x A character string.
#' @param target The target number of characters.
#'
#' @returns A character string with spaces prepended to `x` to achieve the
#'   target number of characters.
#' @noRd
prespace <- function(x, target) {
  n <- target - nchar(x)
  paste0(strrep(" ", n), x)
}
