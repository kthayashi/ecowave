#' `ecowave` population growth models
#'
#' @returns An object of class `ecowave_model`.
#' @name ecowave_models
NULL

#' @rdname ecowave_models
#' @details
#' ## Beverton-Holt model
#'
#' \eqn{
#' N_1 = \lambda_1 N_1 / (1 + \alpha_{11} N_1 + \alpha_{12} N_2) \\
#' N_2 = \lambda_2 N_2 / (1 + \alpha_{21} N_1 + \alpha_{22} N_2)
#' }
#' @export
beverton_holt <- function() {
  ecowave_model(
    N1 = lambda[1]*N[1]/(1 + alpha[1, 1]*N[1] + alpha[1, 2]*N[2]),
    N2 = lambda[2]*N[2]/(1 + alpha[2, 1]*N[1] + alpha[2, 2]*N[2]),
    params = list(lambda = 2, alpha = c(2, 2))
  )
}

#' @rdname ecowave_models
#' @details
#' ## Beverton-Holt model (alternative parameterization)
#'
#' \eqn{
#' N_1 = \lambda_1 N_1 / [1 + \beta_1 (N_1 + \alpha_1 N_2)] \\
#' N_2 = \lambda_2 N_2 / [1 + \beta_2 (\alpha_2 N_1 + N_2)]
#' }
#' @export
beverton_holt_alt <- function() {
  ecowave_model(
    N1 = lambda[1]*N[1]/(1 + beta[1]*(N[1] + alpha[1]*N[2])),
    N2 = lambda[2]*N[2]/(1 + beta[2]*(alpha[2]*N[1] + N[2])),
    params = list(lambda = 2, alpha = 2, beta = 2)
  )
}

#' Create an `ecowave` population growth model
#'
#' @param N1 An expression for the density of species 1.
#' @param N2 An expression for the density of species 2.
#' @param params A named list that gives the length or dimensions of parameters.
#'
#' @returns An object of class `ecowave_model`.
#' @seealso [ecowave_models]
#' @export
ecowave_model <- function(N1, N2, params = list()) {
  checkmate::assert_false(missing(N1))
  checkmate::assert_false(missing(N2))

  x <- list(N1 = substitute(N1), N2 = substitute(N2))
  validate_ecowave_model(new_ecowave_model(x, params = params))
}

#' Construct an object of class `ecowave_model`
#'
#' @param x A named list of unevaluated expressions that define the model.
#' @inheritParams ecowave_model
#'
#' @returns An object of class `ecowave_model`.
#' @noRd
new_ecowave_model <- function(x = list(), params = list()) {
  checkmate::assert_list(x, types = "call")
  checkmate::assert_list(params, types = "numeric")

  structure(x, class = c("ecowave_model", "list"), params = params)
}

#' Validate an object of class `ecowave_model`
#'
#' @param x An object of class `ecowave_model`.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_model <- function(x) {
  checkmate::assert_list(x, len = 2)
  checkmate::assert_names(
    names(x),
    type = "unique",
    identical.to = c("N1", "N2")
  )

  checkmate::assert_list(attr(x, "params"), types = "vector")
  params <- names(attr(x, "params"))
  vars <- unique(unlist(lapply(x, all.vars), use.names = FALSE))
  checkmate::assert_names(
    c("N", params),
    type = "unique",
    permutation.of = vars
  )

  x
}
