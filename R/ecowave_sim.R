#' Class `ecowave_sim` for \pkg{ecowave} simulation results
#'
#' @description
#' Objects of class `ecowave_sim` and relatives are named lists that store
#' simulation results and settings in the following elements:
#'
#' * __x__: The spatial grid as a numeric vector of length `nodes`.
#'
#' * __y__: Simulation results as a named list of `(iter + 1)` \eqn{\times}
#' `nodes` matrices of population densities.
#'
#' * __model__: An object of class `ecowave_model`, recorded after any
#' modifications specified by `params_model`.
#'
#' * __kernel__: A named list of `ecowave_kernel` objects, recorded after any
#' modifications specified by `params_kernel`.
#'
#' * __args__: A named list of other arguments passed to the simulation function.
#'
#' Class `ecowave_sim_IDE` is a subclass that inherits from `ecowave_sim`.
#'
#' @name ecowave_sim
#' @aliases ecowave_sim_IDE
#'
#' @seealso [plot.ecowave_sim()]
NULL

#' Construct an object of class `ecowave_sim_IDE`
#'
#' @details See [ecowave_sim] for details.
#'
#' @returns An object of class `ecowave_sim_IDE`.
#' @noRd
ecowave_sim_IDE <- function(x, y, model, kernel, args) {
  x <- new_ecowave_sim(
    x = x,
    y = y,
    model = model,
    kernel = kernel,
    args = args,
    class = "ecowave_sim_IDE"
  )

  validate_ecowave_sim(x)
}

#' Construct an object of class `ecowave_sim`
#'
#' @param ... Potential arguments (currently unused).
#' @param class Optional subclasses.
#'
#' @details See [ecowave_sim] for details.
#'
#' @returns An object of class `ecowave_sim`.
#' @noRd
new_ecowave_sim <- function(x = numeric(),
                            y = list(),
                            model = list(),
                            kernel = list(),
                            args = list(),
                            ...,
                            class = character()) {
  checkmate::assert_numeric(x)
  checkmate::assert_list(y)
  checkmate::assert_list(model)
  checkmate::assert_list(kernel)
  checkmate::assert_list(args)
  checkmate::assert_character(class)

  structure(
    list(
      x = x,
      y = y,
      model = model,
      kernel = kernel,
      args = args
    ),
    class = c(class, "ecowave_sim", "list")
  )
}

#' Validate an object of class `ecowave_sim`
#'
#' @param x An object of class `ecowave_sim`.
#'
#' @details See [ecowave_sim] for details.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_sim <- function(x) {
  # x must be a non-empty numeric vector
  checkmate::assert_numeric(x$x, min.len = 1)

  # y must be a non-empty named list of numeric elements
  checkmate::assert_list(x$y, types = "numeric", min.len = 1, names = "strict")

  # model must be an object of class ecowave_model
  checkmate::assert_class(x$model, classes = "ecowave_model")

  # kernel must be a named list of ecowave_kernel objects
  checkmate::assert_list(x$kernel, types = "ecowave_kernel", names = "strict")

  # args must be a named list of select element types
  checkmate::assert_list(
    x$args,
    types = c("numeric", "character", "logical", "list"),
    names = "strict"
  )

  x
}

#' @rdname ecowave_sim
#'
#' @param x
#' An \R object to print or test.
#'
#' @param ...
#' Potential arguments passed to [str()] that control display of simulation
#' results (specifically `x` and `y`).
#'
#' @returns `print()` returns `x` invisibly.
#' @export
print.ecowave_sim <- function(x, ...) {
  n <- 12
  w <- 80

  cat("\n")

  cat(
    "Simulation of class ",
    class(x)[grep("ecowave_sim", class(x))][1],
    "\n",
    sep = ""
  )

  cat("\n")

  mn <- if (length(x$model) > 0) {
    if (length(x$model$name) > 0) {
      x$model$name
    } else {
      "<unnamed>"
    }
  }

  ms <- paste(prespace("Model:", n), mn)
  ms <- strtrunc(ms, w)
  cat(ms, "\n", sep = "")

  if (is.ecowave_sim_IDE(x)) {
    kn <- sapply(x$kernel, \(x) c(x$name, "<unnamed>")[1])
    ks <- paste(prespace("Kernel:", n), paste0(kn, collapse = ", "))
    ks <- strtrunc(ks, w)
    cat(ks, "\n", sep = "")
  }

  cat(prespace("Diameter:", n), " ", x$args$diam, "\n", sep = "")
  cat(prespace("Nodes:", n), " ", x$args$nodes, "\n", sep = "")
  cat(prespace("Iterations:", n), " ", x$args$iter, "\n", sep = "")
  cat("\n")

  out <- utils::capture.output(
    utils::str(
      x[c("x", "y")],
      indent.str = strrep(" ", n - 4),
      no.list = TRUE,
      ...
    )
  )

  out <- gsub("List of [0-9]+$", "", out)
  cat(paste0(out, collapse = "\n"), "\n", sep = "")
  cat("\n")

  invisible(x)
}

#' @rdname ecowave_sim
#' @returns `is.ecowave_sim()` and relatives return `TRUE` or `FALSE`.
#' @export
is.ecowave_sim <- function(x) {
  inherits(x, "ecowave_sim")
}

#' @rdname ecowave_sim
#' @export
is.ecowave_sim_IDE <- function(x) {
  inherits(x, "ecowave_sim_IDE")
}
