#' Plot method for class `ecowave_sim_IDE`
#'
#' @param x An object of class `ecowave_sim_IDE`.
#' @param t A numeric vector of times at which to plot simulation results, where
#'   0 \eqn{\leq} `t` \eqn{\leq} `iterations` (the default).
#' @param col A vector of line colors, where `col[i]` is the color for species
#'   `i`.
#' @param legend Logical: whether to add a legend to the plot. Default is
#'   `FALSE`.
#' @param args_plot A list of potential arguments passed to [base::plot()].
#' @param args_lines A list of potential arguments passed to
#'   [graphics::lines()].
#' @param args_legend A list of potential arguments passed to
#'   [graphics::legend()].
#' @param ... Other potential arguments.
#'
#' @seealso [simulate_IDE()]
#' @export
#'
#' @inherit simulate_IDE examples
plot.ecowave_sim_IDE <- function(x,
                                 t = x$config$iterations,
                                 col = c("red", "blue"),
                                 legend = FALSE,
                                 args_plot = list(),
                                 args_lines = list(),
                                 args_legend = list(),
                                 ...) {
  checkmate::assert_class(x, "ecowave_sim_IDE")

  iterations <- x$config$iterations
  checkmate::assert_integerish(
    t,
    lower = 0,
    upper = iterations,
    min.len = 1,
    max.len = iterations + 1
  )

  n_sp <- x$model$n_sp
  checkmate::assert_vector(col, min.len = n_sp, max.len = 2)

  checkmate::assert_logical(legend, len = 1)

  checkmate::assert_list(args_plot)

  if (!is.null(names(args_plot))) {
    checkmate::assert_names(
      names(args_plot),
      type = "unique",
      disjunct.from = c("x", "type")
    )
  }

  checkmate::assert_list(args_lines)

  if (!is.null(names(args_lines))) {
    checkmate::assert_names(
      names(args_lines),
      type = "unique",
      disjunct.from = c("x", "y", "col", "lty")
    )
  }

  checkmate::assert_list(args_legend)

  if (!is.null(names(args_legend))) {
    checkmate::assert_names(
      names(args_legend),
      type = "unique",
      disjunct.from = c("legend", "lty")
    )
  }

  args_dots <- list(...)

  if (length(args_dots) > 0) {
    checkmate::assert_names(
      names(args_dots),
      type = "unique",
      disjunct.from = c(names(args_plot), "x", "type"),
      .var.name = "..."
    )
  }

  # Get focal results
  results <- x$results
  results_t <- lapply(results, \(i) i[t + 1, , drop = FALSE])

  # Prepare axes
  xseq <- x$domain$x
  xmin <- min(xseq)
  xmax <- max(xseq)
  ymax <- max(unlist(results_t))

  # Prepare plot arguments
  .args_plot <- utils::modifyList(
    list(
      x = xseq,
      type = "n",
      xlim = c(xmin, xmax),
      ylim = c(0, ymax),
      xlab = "Space",
      ylab = "Population density"
    ),
    c(args_plot, args_dots)
  )

  # Prepare plot
  do.call("plot", .args_plot)

  # Add lines
  for (i in 1:length(t)) {
    for (j in 1:n_sp) {
      # Prepare lines arguments
      .args_lines <- utils::modifyList(
        list(
          x = xseq,
          y = results_t[[j]][i, ],
          col = col[j],
          lty = (length(t):1)[i]
        ),
        args_lines
      )

      # Plot lines
      do.call("lines", .args_lines)
    }
  }

  # Add legend
  if (legend) {
    # Prepare legend arguments
    .args_legend <- utils::modifyList(
      list(x = "topright", legend = t, lty = length(t):1, title = "Time"),
      args_legend
    )

    # Plot legend
    do.call("legend", .args_legend)
  }
}
