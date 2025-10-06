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
