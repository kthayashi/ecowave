#' Population growth models
#'
#' @returns An object of class `ecowave_model`.
#' @seealso [ecowave_model()]
#' @name ecowave_models
NULL

#' @rdname ecowave_models
#' @details
#' ## Beverton-Holt model
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / (1 + \alpha_{11} N_{1,t} + \alpha_{12} N_{2,t}) \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / (1 + \alpha_{21} N_{1,t} + \alpha_{22} N_{2,t})
#' }
#' @export
beverton_holt <- function() {
  ecowave_model(
    N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2),
    N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2),
    params = list(
      lambda1 = 0, alpha11 = 0, alpha12 = 0,
      lambda2 = 0, alpha21 = 0, alpha22 = 0
    )
  )
}

#' @rdname ecowave_models
#' @details
#' ## Beverton-Holt model (alternative parameterization)
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / [1 + \beta_1 (N_{1,t} + \alpha_1 N_{2,t})] \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / [1 + \beta_2 (\alpha_2 N_{1,t} + N_{2,t})]
#' }
#' @export
beverton_holt_alt <- function() {
  ecowave_model(
    N1 = lambda1 * N1 / (1 + beta1 * (N1 + alpha1 * N2)),
    N2 = lambda2 * N2 / (1 + beta2 * (alpha2 * N1 + N2)),
    params = list(
      lambda1 = 0, beta1 = 0, alpha1 = 0,
      lambda2 = 0, beta2 = 0, alpha2 = 0
    )
  )
}

#' @rdname ecowave_models
#' @details
#' ## Ricker model
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} e^{-\alpha_{11} N_{1,t} - \alpha_{12} N_{2,t}} \\
#' N_{2,t+1} = \lambda_2 N_{2,t} e^{-\alpha_{21} N_{1,t} - \alpha_{22} N_{2,t}}
#' }
#' @export
ricker <- function() {
  ecowave_model(
    N1 = lambda1 * N1 * exp(-alpha11 * N1 - alpha12 * N2),
    N2 = lambda2 * N2 * exp(-alpha21 * N1 - alpha22 * N2),
    params = list(
      lambda1 = 0, alpha11 = 0, alpha12 = 0,
      lambda2 = 0, alpha21 = 0, alpha22 = 0
    )
  )
}

#' Create a population growth model
#'
#' @param N1 An expression for the density of species 1.
#' @param N2 An expression for the density of species 2.
#' @param params A named list of default parameter values (see Details).
#'
#' @details
#' Parameters should be given 'null' default values that will effectively
#' eliminate the corresponding species from the model.
#'
#' @returns An object of class `ecowave_model`.
#' @seealso [ecowave_models]
#' @export
#'
#' @examples
#' geometric <- ecowave_model(
#'   N1 = r1 * N1,
#'   N2 = r2 * N2,
#'   params = list(r1 = 0, r2 = 0)
#' )
ecowave_model <- function(N1, N2, params = list()) {
  checkmate::assert_false(missing(N1))
  checkmate::assert_false(missing(N2))

  x <- list(N1 = substitute(N1), N2 = substitute(N2))
  validate_ecowave_model(new_ecowave_model(x, params = params))
}

#' Construct an object of class `ecowave_model`
#'
#' @param x A named list of expressions that define the model.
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

  len_params <- unlist(lapply(attr(x, "params"), length), use.names = FALSE)
  checkmate::assert_true(all(len_params == 1))

  params <- names(attr(x, "params"))
  vars <- unique(unlist(lapply(x, all.vars), use.names = FALSE))
  checkmate::assert_names(
    c(params, "N1", "N2"),
    type = "unique",
    permutation.of = vars
  )

  x
}

#' Print method for `ecowave_model`
#'
#' @param x An object of class `ecowave_model`.
#' @param ... Other potential arguments.
#'
#' @export
print.ecowave_model <- function(x, ...) {
  if (length(x) > 0) {
    cat(paste(names(x), "=", lapply(x, deparse), collapse = "\n"))
  } else {
    print.default(x)
  }
}
