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

#' Create a dispersal kernel
#'
#' @param x An expression that defines the kernel.
#' @param params A named list of default parameter values.
#' @param id An optional name for the kernel.
#'
#' @details
#' The expression supplied to `x` must contain the variable `x`, which
#' represents the distances over which to compute dispersal probabilities. This
#' expression should be defined to return unstandardized kernels (i.e., those
#' that do not necessarily sum to one).
#'
#' @returns An object of class `ecowave_kernel`.
#' @seealso [ecowave_kernels]
#' @export
#'
#' @examples
#' # Uniform dispersal kernel
#' uniform <- ecowave_kernel(
#'   stats::dunif(x, min = min, max = max),
#'   params = list(min = -1, max = 1)
#' )
ecowave_kernel <- function(x, params, id = NULL) {
  checkmate::assert_false(missing(x))

  validate_ecowave_kernel(
    new_ecowave_kernel(substitute(x), params = params, id = id)
  )
}

#' Construct an object of class `ecowave_kernel`
#'
#' @inheritParams ecowave_kernel
#'
#' @returns An object of class `ecowave_kernel`.
#' @noRd
new_ecowave_kernel <- function(x = call("function"),
                               params = list(),
                               id = character()) {
  checkmate::assert_class(x, classes = "call")
  checkmate::assert_list(params, types = "numeric")
  checkmate::assert_character(id, null.ok = TRUE)

  structure(x, class = c("ecowave_kernel", "call"), params = params, id = id)
}

#' Validate an object of class `ecowave_kernel`
#'
#' @param x An object of class `ecowave_kernel`.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_kernel <- function(x) {
  checkmate::assert_class(x, classes = "call")

  params <- attr(x, "params")
  checkmate::assert_list(params, types = "numeric", names = "unique")

  vars <- all.vars(x)
  checkmate::assert_names(
    c(names(params), "x"),
    type = "unique",
    permutation.of = vars
  )

  len_params <- unlist(lapply(params, length), use.names = FALSE)
  checkmate::assert_true(all(len_params == 1))

  id <- attr(x, "id")
  checkmate::assert_string(id, null.ok = TRUE)

  x
}

#' Print method for class `ecowave_kernel`
#'
#' @param x An object of class `ecowave_kernel`.
#' @param ... Other potential arguments.
#'
#' @seealso [ecowave_kernels], [ecowave_kernel()]
#' @export
print.ecowave_kernel <- function(x, ...) {
  if (identical(x, new_ecowave_kernel())) {
    print.default(x)
  } else {
    cat(deparse(x), "\n")
  }

  invisible(x)
}
