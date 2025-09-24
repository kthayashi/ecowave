#' Dispersal kernels
#'
#' @returns An object of class `ecowave_kernel`.
#' @seealso [ecowave_kernel()]
#' @name ecowave_kernels
NULL

#' @rdname ecowave_kernels
#' @export
gaussian <- function() {
  ecowave_kernel(
    x = stats::dnorm(x, mean = 0, sd = sd),
    params = list(sd = 1)
  )
}

#' @rdname ecowave_kernels
#' @export
exponential <- function() {
  ecowave_kernel(
    x = stats::dexp(abs(x), rate = rate),
    params = list(rate = 1)
  )
}

#' @rdname ecowave_kernels
#' @export
delta <- function() {
  ecowave_kernel(
    x = ifelse(x == 0, 1, 0),
    params = list()
  )
}

#' Create a dispersal kernel
#'
#' @param x An expression that defines the kernel (see Details).
#' @param params A named list of default parameter values.
#'
#' @details
#' Objects of class `ecowave_kernel` can be defined to return unstandardized
#' kernels (i.e., do not necessarily sum to one).
#'
#' @returns An object of class `ecowave_kernel`.
#' @seealso [ecowave_kernels]
#' @export
#'
#' @examples
#' uniform <- ecowave_kernel(
#'   x = stats::dunif(x, min = min, max = max),
#'   params = list(min = -1, max = 1)
#' )
ecowave_kernel <- function(x, params = list()) {
  checkmate::assert_false(missing(x))

  validate_ecowave_kernel(new_ecowave_kernel(substitute(x), params = params))
}

#' Construct an object of class `ecowave_kernel`
#'
#' @inheritParams ecowave_kernel
#'
#' @returns An object of class `ecowave_kernel`.
#' @noRd
new_ecowave_kernel <- function(x = call("function"), params = list()) {
  checkmate::assert_class(x, classes = "call")
  checkmate::assert_list(params, types = "numeric")

  structure(x, class = c("ecowave_kernel", "call"), params = params)
}

#' Validate an object of class `ecowave_kernel`
#'
#' @param x An object of class `ecowave_kernel`.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_kernel <- function(x) {
  len_params <- unlist(lapply(attr(x, "params"), length), use.names = FALSE)
  checkmate::assert_true(all(len_params == 1))

  params <- names(attr(x, "params"))
  vars <- all.vars(x)
  checkmate::assert_names(
    c(params, "x"),
    type = "unique",
    permutation.of = vars
  )

  x
}

#' Print method for `ecowave_kernel`
#'
#' @param x An object of class `ecowave_kernel`.
#' @param ... Other potential arguments.
#'
#' @export
print.ecowave_kernel <- function(x, ...) {
  if (x != new_ecowave_kernel()) {
    cat(deparse(x))
  } else {
    print.default(x)
  }
}
