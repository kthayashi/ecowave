#' Plot method for class `ecowave_sim`
#'
#' Plot simulated population densities (y) across the spatial domain (x) at
#' select time points.
#'
#' @param x
#' An object of class `ecowave_sim`.
#'
#' @param t
#' An integer vector of time points to plot. Values must be unique from `0`
#' (initial state) to `iter` (final state, the default), where `iter` is the
#' number of simulation iterations ran as recorded in `x`.
#'
#' @param col
#' A vector of line colors for each species. May be one of the following: (1)
#' The name of a color palette in [palette.pals] (case-sensitive, default is
#' `"Set 1"`). (2) Indices of colors in the current color [palette]. (3)
#' Character strings specifying colors.
#'
#' @param lty
#' An integer or character vector of line types for each time point. Default is
#' to cycle through named line types.
#'
#' @param lwd
#' A numeric vector of line widths for each time point. Default is `1` for all
#' time points.
#'
#' @param legend
#' Logical: add a legend for line types and widths? Default is `FALSE`.
#'
#' @param ...
#' Potential arguments passed to [plot.default()].
#'
#' @param args_lines
#' A named list of potential arguments passed to [lines()].
#'
#' @param args_legend
#' A named list of potential arguments passed to [legend()]. Ignored if `legend`
#' is `FALSE`.
#'
#' @details
#' `col` is applied to each species in the order listed in `x`. Similarly, `lty`
#' and `lwd` are applied to each time point in the order specified in `t`.
#' Values supplied to these arguments will be recycled or trimmed as needed to
#' match the number of elements (species, time points) to be plotted.
#'
#' @export
#'
#' @seealso [ecowave_sim]
#'
#' @inherit sim_IDE examples
plot.ecowave_sim <- function(x,
                             t = NULL,
                             col = NULL,
                             lty = NULL,
                             lwd = NULL,
                             legend = FALSE,
                             ...,
                             args_lines = list(),
                             args_legend = list()) {
  # x must be an object of class ecowave_sim
  checkmate::assert_class(x, "ecowave_sim")

  # Extract info about state variables
  states <- names(x$y)
  n_states <- length(states)

  # t must be a non-empty vector of unique integers between 0 and iter
  iter <- x$args$iter
  t <- t %||% iter
  checkmate::assert_integerish(
    t,
    lower = 0,
    upper = iter,
    any.missing = FALSE,
    min.len = 1,
    unique = TRUE
  )

  # Resolve potential color palette name passed to col (case-sensitive)
  col <- col %||% "Set 1"
  if (
    is.character(col) &&
    length(col) == 1 &&
    col %in% grDevices::palette.pals()
  ) {
    col <- grDevices::palette.colors(n_states, col)
  }

  # Resolve potential color palette indices passed to col
  # col = 0 is not supported
  if (is.numeric(col)) {
    pal <- grDevices::palette()
    col <- pal[reindex(col, length(pal))]
  }

  # col must now be a non-empty character vector
  checkmate::assert_character(col, any.missing = FALSE, min.len = 1)

  # Recycle or trim colors to match the number of states
  col <- rep_len(col, n_states)

  # Resolve potential line type indices passed to lty
  # lty = 0 is not supported
  lty <- lty %||% match(t, sort(t, decreasing = TRUE))
  if (is.numeric(lty)) {
    lnm <- c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")
    lty <- lnm[reindex(lty, length(lnm))]
  }

  # lty must now be a non-empty character vector
  # lty = "blank" is not supported
  checkmate::assert_character(lty, any.missing = FALSE, min.len = 1)
  checkmate::assert_disjunct(lty, "blank")

  # Recycle or trim line types to match the number of times
  lty <- rep_len(lty, length(t))

  # lwd must be a non-empty numeric vector
  # lwd = 0 is not supported
  lwd <- lwd %||% 1
  checkmate::assert_numeric(lwd, lower = 0, any.missing = FALSE, min.len = 1)
  checkmate::assert_true(all(lwd > 0))

  # Recycle of trim line widths to match the number of times
  lwd <- rep_len(lwd, length(t))

  # legend must be logical of length 1
  checkmate::assert_logical(legend, any.missing = FALSE, len = 1)

  # Capture potential arguments to plot in list
  args_plot <- list(...)

  # args_plot must not include reserved formals
  formals_plot <- c("x", "y", "type")
  checkmate::assert_disjunct(
    names(args_plot),
    formals_plot,
    .var.name = "names(list(...))"
  )

  # args_lines must be a named list that does not include reserved formals
  formals_lines <- c("x", "y", "col", "lty", "lwd")
  checkmate::assert_list(args_lines, names = "strict")
  checkmate::assert_disjunct(names(args_lines), formals_lines)

  # Get focal simulation results
  yt <- lapply(x$y, \(yi) yi[t + 1, , drop = FALSE])

  # Prepare axes
  xseq <- x$x
  xmin <- min(xseq)
  xmax <- max(xseq)
  ymax <- max(unlist(yt))

  # Construct plot arguments
  .args_plot <- utils::modifyList(
    list(
      x = xseq,
      y = xseq,
      type = "n",
      xlim = c(xmin, xmax),
      ylim = c(0, ymax),
      xlab = "x",
      ylab = "y"
    ),
    args_plot
  )

  # Draw plot
  do.call(graphics::plot.default, .args_plot)

  # Add lines
  for (i in 1:n_states) {
    for (j in 1:length(t)) {
      # Construct lines arguments
      .args_lines <- utils::modifyList(
        list(
          x = xseq,
          y = yt[[i]][j, ],
          col = col[i],
          lty = lty[j],
          lwd = lwd[j]
        ),
        args_lines
      )

      # Draw lines
      do.call(graphics::lines, .args_lines)
    }
  }

  # Add legend if requested
  if (legend) {
    # args_legend must be a named list that does not include reserved formals
    formals_legend <- c("lty", "lwd")
    checkmate::assert_list(args_legend, names = "strict")
    checkmate::assert_disjunct(names(args_legend), formals_legend)

    # Construct legend arguments
    .args_legend <- utils::modifyList(
      list(
        x = "topright",
        legend = t,
        col = ifelse(length(col) == 1, col, "black"),
        lty = lty,
        lwd = lwd,
        title = "t"
      ),
      args_legend
    )

    # Draw legend
    do.call(graphics::legend, .args_legend)
  }
}
