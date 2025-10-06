#' Prepare output of `simulate_IDE()`
#'
#' @param results A named list of simulation results.
#' @param model A named list of population growth model details.
#' @param kernel A named list of dispersal kernel details.
#' @param kernel_sp1 A named list of dispersal kernel details for species 1.
#' @param kernel_sp2 A named list of dispersal kernel details for species 2.
#' @param domain A named list of spatial domain configurations.
#' @param config A named list of simulation configurations.
#'
#' @returns An object of class `ecowave_sim_IDE`.
#' @noRd
ecowave_sim_IDE <- function(results,
                            model,
                            kernel,
                            kernel_sp1,
                            kernel_sp2,
                            domain,
                            config) {
  validate_ecowave_sim(
    new_ecowave_sim(
      results = results,
      model = model,
      kernel = kernel,
      kernel_sp1 = kernel_sp1,
      kernel_sp2 = kernel_sp2,
      domain = domain,
      config = config,
      class = "ecowave_sim_IDE"
    )
  )
}

#' Construct an object of class `ecowave_sim`
#'
#' @inheritParams ecowave_sim_IDE
#' @param ... Other potential arguments.
#' @param class Optional subclasses to prepend to class `ecowave_sim`.
#'
#' @returns An object of class `ecowave_sim`.
#' @noRd
new_ecowave_sim <- function(results = list(),
                            model = list(),
                            kernel = list(),
                            kernel_sp1 = list(),
                            kernel_sp2 = list(),
                            domain = list(),
                            config = list(),
                            ...,
                            class = character()) {
  checkmate::assert_list(results)
  checkmate::assert_list(model)
  checkmate::assert_list(kernel)
  checkmate::assert_list(kernel_sp1)
  checkmate::assert_list(kernel_sp2)
  checkmate::assert_list(domain)
  checkmate::assert_list(config)
  checkmate::assert_character(class)

  structure(
    list(
      results = results,
      model = model,
      kernel = kernel,
      kernel_sp1 = kernel_sp1,
      kernel_sp2 = kernel_sp2,
      domain = domain,
      config = config
    ),
    ...,
    class = c(class, "ecowave_sim", "list")
  )
}

#' Validate an object of class `ecowave_sim`
#'
#' @param x An object of class `ecowave_sim`.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_sim <- function(x) {
  checkmate::assert_list(
    x$results,
    types = "numeric",
    min.len = 1,
    max.len = 2,
    names = "unique"
  )

  checkmate::assert_list(
    x$model,
    types = c("ecowave_model", "list", "numeric", "character", "null"),
    names = "unique"
  )

  checkmate::assert_list(
    x$kernel,
    types = c("ecowave_kernel", "list", "character", "null"),
    names = "unique"
  )

  checkmate::assert_list(
    x$kernel_sp1,
    types = c("ecowave_kernel", "list", "character", "null"),
    names = "unique"
  )

  checkmate::assert_list(
    x$kernel_sp2,
    types = c("ecowave_kernel", "list", "character", "null"),
    names = "unique"
  )

  checkmate::assert_list(
    x$domain,
    types = c("numeric", "null"),
    names = "unique"
  )

  checkmate::assert_list(
    x$config,
    types = c("numeric", "null"),
    names = "unique"
  )

  x
}

#' Print method for class `ecowave_sim`
#'
#' @param x An object of class `ecowave_sim`.
#' @param ... Potential arguments passed to [utils::str()] for printing results.
#'
#' @seealso [simulate_IDE()]
#' @export
print.ecowave_sim <- function(x, ...) {
  cat("\n")

  cat("Simulation of class", class(x)[1], "\n")

  cat("\n")

  n <- 12

  cat(
    prespace("Model:", n),
    x$model$id %||% "[unnamed]",
    paste0("(", x$model$n_sp, " species)"),
    "\n"
  )

  if (inherits(x, "ecowave_sim_IDE")) {
    cat(paste0(prespace("Kernel:", n), " "))

    if (x$model$n_sp == 1) {
      cat(x$kernel$id %||% "[unnamed]", "\n")
    } else {
      cat(
        paste(
          x$kernel_sp1$id %||% "[unnamed]",
          x$kernel_sp2$id %||% "[unnamed]",
          sep = ", "
        ),
        "\n"
      )
    }

    cat(prespace("Nodes:", n), x$domain$nodes, "\n")
  }

  cat(prespace("Iterations:", n), x$config$iterations, "\n")

  cat("\n")

  cat(prespace("Results:", n), "\n")

  utils::str(x$results, indent.str = strrep(" ", n - 7), no.list = TRUE, ...)

  cat("\n")

  invisible(x)
}
