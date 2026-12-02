#' Population growth models
#'
#' @param n The number of species to include in the model.
#'
#' @details
#' The following models are provided as one- or two-species systems:
#'
#' @returns An object of class `ecowave_model`.
#' @name ecowave_models
#'
#' @seealso [ecowave_model()]
#'
#' @examples
#' # Create one- or two-species versions of a model
#' beverton_holt(1)
#' beverton_holt(2)
NULL

#' @rdname ecowave_models
#'
#' @details
#' ## Beverton-Holt model
#'
#' One species:
#'
#' \eqn{N_{t+1} = \lambda N_t / (1 + \alpha N_t)}
#'
#' Two species:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / (1 + \alpha_{11} N_{1,t} + \alpha_{12} N_{2,t}) \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / (1 + \alpha_{21} N_{1,t} + \alpha_{22} N_{2,t})
#' }
#'
#' @export
beverton_holt <- function(n) {
  checkmate::assert_choice(n, choices = c(1, 2))

  if (n == 1) {
    ecowave_model(
      alist(N = lambda * N / (1 + alpha * N)),
      params = list(lambda = 1.25, alpha = 0.1),
      name = "Beverton-Holt"
    )
  } else {
    ecowave_model(
      alist(
        N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2),
        N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2)
      ),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1
      ),
      name = "Beverton-Holt"
    )
  }
}

#' @rdname ecowave_models
#'
#' @details
#' ## Ricker model
#'
#' One species:
#'
#' \eqn{N_{t+1} = \lambda N_t e^{-\alpha N_t}}
#'
#' Two species:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} e^{-\alpha_{11} N_{1,t} - \alpha_{12} N_{2,t}} \\
#' N_{2,t+1} = \lambda_2 N_{2,t} e^{-\alpha_{21} N_{1,t} - \alpha_{22} N_{2,t}}
#' }
#'
#' @export
ricker <- function(n) {
  checkmate::assert_choice(n, choices = c(1, 2))

  if (n == 1) {
    ecowave_model(
      alist(N = lambda * N * exp(-alpha * N)),
      params = list(lambda = 1.25, alpha = 0.1),
      name = "Ricker"
    )
  } else {
    ecowave_model(
      alist(
        N1 = lambda1 * N1 * exp(-alpha11 * N1 - alpha12 * N2),
        N2 = lambda2 * N2 * exp(-alpha21 * N1 - alpha22 * N2)
      ),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1
      ),
      name = "Ricker"
    )
  }
}
