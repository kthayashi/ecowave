#' Dispersal kernels
#'
#' @details
#' Kernels and their parameters are described in the order listed above:
#'
#' @returns An object of class `ecowave_kernel`.
#' @seealso [ecowave_kernel()]
#' @name ecowave_kernels
NULL

#' @rdname ecowave_kernels
#'
#' @details
#' ## Normal distribution
#'
#' * `sd`: Standard deviation.
#'
#' @export
normal <- function() {
  ecowave_kernel(
    stats::dnorm(x, mean = 0, sd = sd),
    params = list(sd = 1),
    id = "normal"
  )
}

#' @rdname ecowave_kernels
#'
#' @details
#' ## Exponential distribution
#'
#' * `rate`: Exponential rate.
#'
#' @export
exponential <- function() {
  ecowave_kernel(
    stats::dexp(abs(x), rate = rate),
    params = list(rate = 1),
    id = "exponential"
  )
}

#' @rdname ecowave_kernels
#'
#' @details
#' ## Kronecker delta function
#'
#' Returns 1 when `x` is 0; otherwise returns 0. Discrete analog of the
#' Dirac delta function. Used to simulate no dispersal. Takes no parameters.
#'
#' @export
delta <- function() {
  ecowave_kernel(
    ifelse(x == 0, 1, 0),
    params = list(),
    id = "delta"
  )
}
