#' Population growth models
#'
#' @param n_sp The number of species to be included in the model (1 or 2).
#'
#' @details
#' Models are described in the order listed above:
#'
#' @returns An object of class `ecowave_model`.
#' @seealso [ecowave_model()]
#' @name ecowave_models
#'
#' @examples
#' # Get single- or two-species versions of a model
#' beverton_holt(1)
#' beverton_holt(2)
NULL

#' @rdname ecowave_models
#'
#' @details
#' ## Beverton-Holt model
#'
#' Single-species model:
#'
#' \eqn{N_{t+1} = \lambda N_t / (1 + \alpha N_t)}
#'
#' Two-species model:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / (1 + \alpha_{11} N_{1,t} + \alpha_{12} N_{2,t}) \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / (1 + \alpha_{21} N_{1,t} + \alpha_{22} N_{2,t})
#' }
#'
#' @export
beverton_holt <- function(n_sp) {
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  if (n_sp == 1) {
    ecowave_model_1sp(
      N = lambda * N / (1 + alpha * N),
      params = list(lambda = 1.25, alpha = 0.1),
      id = "beverton_holt"
    )
  } else {
    ecowave_model_2sp(
      N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2),
      N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1
      ),
      id = "beverton_holt"
    )
  }
}

#' @rdname ecowave_models
#'
#' @details
#' ## Beverton-Holt model (alternative parameterization)
#'
#' Single-species model:
#'
#' \eqn{N_{t+1} = \lambda N_t / (1 + \beta N_t)}
#'
#' Two-species model:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / [1 + \beta_1 (N_{1,t} + \alpha_1 N_{2,t})] \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / [1 + \beta_2 (\alpha_2 N_{1,t} + N_{2,t})]
#' }
#'
#' @export
beverton_holt_alt <- function(n_sp) {
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  if (n_sp == 1) {
    ecowave_model_1sp(
      N = lambda * N / (1 + beta * N),
      params = list(lambda = 1.25, beta = 0.1),
      id = "beverton_holt_alt"
    )
  } else {
    ecowave_model_2sp(
      N1 = lambda1 * N1 / (1 + beta1 * (N1 + alpha1 * N2)),
      N2 = lambda2 * N2 / (1 + beta2 * (alpha2 * N1 + N2)),
      params = list(
        lambda1 = 1.25, beta1 = 0.1, alpha1 = 0.95,
        lambda2 = 1.25, beta2 = 0.1, alpha2 = 1.05
      ),
      id = "beverton_holt_alt"
    )
  }
}

#' @rdname ecowave_models
#'
#' @details
#' ## Ricker model
#'
#' Single-species model:
#'
#' \eqn{N_{t+1} = \lambda N_t e^{-\alpha N_t}}
#'
#' Two-species model:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} e^{-\alpha_{11} N_{1,t} - \alpha_{12} N_{2,t}} \\
#' N_{2,t+1} = \lambda_2 N_{2,t} e^{-\alpha_{21} N_{1,t} - \alpha_{22} N_{2,t}}
#' }
#'
#' @export
ricker <- function(n_sp) {
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  if (n_sp == 1) {
    ecowave_model_1sp(
      N = lambda * N * exp(-alpha * N),
      params = list(lambda = 1.25, alpha = 0.1),
      id = "ricker"
    )
  } else {
    ecowave_model_2sp(
      N1 = lambda1 * N1 * exp(-alpha11 * N1 - alpha12 * N2),
      N2 = lambda2 * N2 * exp(-alpha21 * N1 - alpha22 * N2),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1
      ),
      id = "ricker"
    )
  }
}
