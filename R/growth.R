#' Compute population growth
#'
#' @param N A named list of densities of species 1 (`N1`) and species 2 (`N2`).
#' @param params A named list of parameter values.
#' @param model An object of class `ecowave_model`.
#'
#' @returns A named list of densities of species 1 (`N1`) and species 2 (`N2`)
#' after implementing population growth for a single time step.
#' @export
#'
#' @examples
#' N <- list(N1 = 1, N2 = 1)
#'
#' params <- list(
#'   lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095,
#'   lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1
#' )
#'
#' growth(N = N, params = params, model = beverton_holt())
growth <- function(N, params = list(), model) {
  checkmate::assert_class(model, classes = "ecowave_model")

  checkmate::assert_list(N, types = "numeric", len = 2)

  checkmate::assert_names(
    names(N),
    type = "unique",
    identical.to = c("N1", "N2")
  )

  len_N <- unlist(lapply(N, length), use.names = FALSE)
  checkmate::assert_true(len_N[1] == len_N[2])

  checkmate::assert_list(
    params,
    types = "numeric",
    len = length(attr(model, "params"))
  )

  if (length(params) > 0) {
    checkmate::assert_names(
      names(params),
      type = "unique",
      permutation.of = names(attr(model, "params"))
    )
  }

  len_params <- unlist(lapply(params, length), use.names = FALSE)
  checkmate::assert_true(all(len_params %in% c(1, len_N[1])))

  lapply(model, \(x) eval(x, c(N, params)))
}
