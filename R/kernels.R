#' Dispersal kernels
#'
#' @details
#' The following kernels are provided:
#'
#' @returns An object of class `ecowave_kernel`.
#' @name ecowave_kernels
#'
#' @seealso [ecowave_kernel()]
#'
#' @examples
#' # Create kernels
#' normal()
#' exponential()
NULL

#' @rdname ecowave_kernels
#'
#' @details
#' ## Normal (Gaussian) distribution
#'
#' \eqn{K(x) = \frac{1}{\sqrt{2 \pi \sigma^2}} e^{-x^2 / 2 \sigma^2}}
#'
#' @importFrom stats dnorm
#' @export
normal <- function() {
  ecowave_kernel(
    alist(x = dnorm(x, mean = 0, sd = sigma)),
    params = list(sigma = 1),
    name = "Normal"
  )
}

#' @rdname ecowave_kernels
#' @export
gaussian <- function() {
  x <- normal()
  x$name <- "Gaussian"
  x
}

#' @rdname ecowave_kernels
#'
#' @details
#' ## Exponential distribution
#'
#' \eqn{
#'   K(x) =
#'   \begin{cases}
#'     \lambda e^{-\lambda x} \quad (x \ge 0) \\
#'     0 \quad (x < 0)
#'   \end{cases}
#' }
#'
#' @importFrom stats dexp
#' @export
exponential <- function() {
  ecowave_kernel(
    alist(x = dexp(x, rate = lambda)),
    params = list(lambda = 1),
    name = "Exponential"
  )
}

#' @rdname ecowave_kernels
#'
#' @details
#' ## Dirac delta function (see note)
#'
#' \eqn{
#'   K(x) =
#'   \begin{cases}
#'     0 \quad (x \neq 0) \\
#'     \infty \quad (x = 0)
#'   \end{cases}
#' }
#'
#' @note
#' The Dirac delta function is implemented as its discrete analog, the
#' Kronecker delta function, such that the function returns 1 when `x` is 0 (as
#' determined by comparing against a tolerance, `tol`) and otherwise returns 0.
#' This function can be used to simulate no dispersal.
#'
#' @export
delta <- function() {
  ecowave_kernel(
    alist(x = ifelse(abs(x) < tol, 1, 0)),
    params = list(tol = .Machine$double.eps^0.5),
    name = "Delta"
  )
}
