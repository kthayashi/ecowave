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
#' @references
#' Beverton, R.J.H. & Holt, S.J. (1957). On the Dynamics of Exploited Fish
#' Populations. Fishery Investigations. H. M. Stationery Office, London, UK.
#'
#' Ricker, W.E. (1954). Stock and recruitment. Journal of the Fisheries Research
#' Board of Canada, 11, 559–623.
#'
#' Walker, E.J. & Gilbert, B. (2025). Allee effects and coexistence. The
#' American Naturalist, 205, 559–571. <https://doi.org/10.1086/735419>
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
#' ## Beverton-Holt model with Allee effects
#'
#' Follows Walker and Gilbert (2025). Allee effects are weak if
#' \eqn{B < \lambda - 1} and strong if \eqn{B > \lambda - 1}.
#'
#' One species:
#'
#' \eqn{N_{t+1} = \lambda N_t / [1 + \alpha N_t + B / (1 + N_t / b)]}
#'
#' Two species:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / [1 + \alpha_{11} N_{1,t} + \alpha_{12} N_{2,t} + B_1 / (1 + N_{1,t} / b_1)] \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / [1 + \alpha_{21} N_{1,t} + \alpha_{22} N_{2,t} + B_2 / (1 + N_{2,t} / b_2)]
#' }
#'
#' @export
beverton_holt_allee <- function(n) {
  checkmate::assert_choice(n, choices = c(1, 2))

  if (n == 1) {
    ecowave_model(
      alist(N = lambda * N / (1 + alpha * N + B / (1 + N / b))),
      params = list(lambda = 1.25, alpha = 0.1, B = 0.1, b = 0.2),
      name = "Beverton-Holt with Allee Effects"
    )
  } else {
    ecowave_model(
      alist(
        N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2 + B1 / (1 + N1 / b1)),
        N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2 + B2 / (1 + N2 / b2))
      ),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095, B1 = 0.1, b1 = 0.2,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1, B2 = 0.1, b2 = 0.2
      ),
      name = "Beverton-Holt with Allee Effects"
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

#' @rdname ecowave_models
#'
#' @details
#' ## Ricker model with Allee effects
#'
#' Reparameterized from Walker and Gilbert (2025). Allee effects are weak if
#' \eqn{B < \ln \lambda} and strong if \eqn{B > \ln \lambda}.
#'
#' One species:
#'
#' \eqn{N_{t+1} = \lambda N_t e^{-\alpha N_t - B / (1 + N_t / b)}}
#'
#' Two species:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} e^{-\alpha_{11} N_{1,t} - \alpha_{12} N_{2,t} - B_1 / (1 + N_{1,t} / b_1)} \\
#' N_{2,t+1} = \lambda_2 N_{2,t} e^{-\alpha_{21} N_{1,t} - \alpha_{22} N_{2,t} - B_2 / (1 + N_{2,t} / b_2)}
#' }
#'
#' @export
ricker_allee <- function(n) {
  checkmate::assert_choice(n, choices = c(1, 2))

  if (n == 1) {
    ecowave_model(
      alist(N = lambda * N * exp(-alpha * N - B / (1 + N / b))),
      params = list(lambda = 1.25, alpha = 0.1, B = 0.1, b = 0.2),
      name = "Ricker with Allee Effects"
    )
  } else {
    ecowave_model(
      alist(
        N1 = lambda1 * N1 * exp(-alpha11 * N1 - alpha12 * N2 - B1 / (1 + N1 / b1)),
        N2 = lambda2 * N2 * exp(-alpha21 * N1 - alpha22 * N2 - B2 / (1 + N2 / b2))
      ),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095, B1 = 0.1, b1 = 0.2,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1, B2 = 0.1, b2 = 0.2
      ),
      name = "Ricker with Allee Effects"
    )
  }
}
