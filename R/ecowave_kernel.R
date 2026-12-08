#' Create a dispersal kernel
#'
#' @param expr A named list comprised of a single unevaluated expression.
#' @param params An optional named list of default parameter values.
#' @param name An optional name for the kernel.
#'
#' @returns An object of class `ecowave_kernel`.
#' @export
#'
#' @seealso [ecowave_kernels]
#'
#' @examples
#' # Uniform distribution
#' uniform <- ecowave_kernel(
#'   alist(x = dunif(x, min = a, max = b)),
#'   params = list(a = 0, b = 1),
#'   name = "Uniform"
#' )
#'
#' # Truncated normal distribution
#' truncated_normal <- ecowave_kernel(
#'   alist(x = ifelse(abs(x) < abs(a), dnorm(x, mean = 0, sd = sigma), 0)),
#'   params = list(sigma = 1, a = 2),
#'   name = "Truncated Normal"
#' )
ecowave_kernel <- function(expr, params = NULL, name = NULL) {
  params <- params %||% list()
  name <- name %||% character()
  x <- new_ecowave_kernel(expr, params = params, name = name)
  validate_ecowave_kernel(x)
}

#' Construct an object of class `ecowave_kernel`
#'
#' @inheritParams ecowave_kernel
#'
#' @returns An object of class `ecowave_kernel`.
#' @noRd
new_ecowave_kernel <- function(expr = list(),
                               params = list(),
                               name = character()) {
  checkmate::assert_list(expr)
  checkmate::assert_list(params)
  checkmate::assert_character(name)

  structure(
    list(
      expr = expr,
      params = params,
      name = name
    ),
    class = c("ecowave_kernel", "list")
  )
}

#' Validate an object of class `ecowave_kernel`
#'
#' @param x An object of class `ecowave_kernel`.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_kernel <- function(x) {
  # expr must be a named list comprised of a single call/name
  expr <- x$expr
  checkmate::assert_list(
    expr,
    types = c("call", "name"),
    len = 1,
    names = "strict"
  )

  # The random variable (LHS) must be present in the RHS of expr
  vars <- all.vars(expr[[1]])
  checkmate::assert_subset(names(expr), vars)

  # Non-random variables in expr must not include reserved variables
  nr_vars <- vars[!(vars %in% names(expr))]
  checkmate::assert_disjunct(nr_vars, reserved_vars())

  # params must be a named list of numeric elements
  params <- x$params
  checkmate::assert_list(params, types = "numeric", names = "strict")

  # params must not include the random variable
  checkmate::assert_disjunct(names(params), names(expr))

  # params must not include reserved constants
  checkmate::assert_disjunct(names(params), reserved_consts())

  # params must include only non-random variables in expr
  checkmate::assert_subset(names(params), nr_vars)

  # If supplied:
  # All elements of params must have exactly one element
  # All elements of params must also not be empty
  if (length(params) > 0) {
    checkmate::assert_true({
      len_params <- sapply(params, length)
      all(len_params == 1)
    })
  }

  # If supplied, name must be a character string
  name <- x$name
  if (length(name) > 0) {
    checkmate::assert_string(name)
  }

  x
}

#' Print method for class `ecowave_kernel`
#'
#' @param x An object of class `ecowave_kernel`.
#' @param ... Other potential arguments.
#'
#' @export
#' @noRd
print.ecowave_kernel <- function(x, ...) {
  expr <- x$expr
  if (length(expr) == 0) {
    return(NextMethod())
  }

  lhs <- paste0("K(", names(expr), ")")
  rhs <- deparse1(expr[[1]])

  cat(lhs, "=", rhs)
  cat("\n")

  invisible(x)
}

#' Replacement methods for class `ecowave_kernel`
#'
#' @param x An object of class `ecowave_kernel`.
#'
#' @export
#' @noRd
`$<-.ecowave_kernel` <- function(x, name, value) {
  x <- NextMethod()
  validate_ecowave_kernel(x)
}

#' @export
#' @noRd
`[<-.ecowave_kernel` <- function(x, i, value) {
  x <- NextMethod()
  validate_ecowave_kernel(x)
}

#' @export
#' @noRd
`[[<-.ecowave_kernel` <- function(x, i, value) {
  x <- NextMethod()
  validate_ecowave_kernel(x)
}

#' Is an object an `ecowave_kernel`?
#'
#' @param x An \R object.
#'
#' @returns `TRUE` or `FALSE`.
#' @export
#'
#' @seealso [ecowave_kernel()], [ecowave_kernels]
#'
#' @examples
#' is.ecowave_kernel(beverton_holt(1))
#' is.ecowave_kernel(normal())
is.ecowave_kernel <- function(x) {
  inherits(x, "ecowave_kernel")
}
