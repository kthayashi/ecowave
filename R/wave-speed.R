#' Compute the traveling wave speed for an IDE
#'
#' @param x An object of class `ecowave_sim_IDE`.
#' @param ... Other potential arguments.
#' @param method Compute the wave speed with:
#'   * `"numerical"`: numerical simulation results (the default).
#'   * `"analytical"`: the analytical solution (if available).
#' @param from The initial time step for numerical calculation of the wave
#'   speed, where 0 \eqn{\leq} `from` \eqn{<} `iterations`.*
#' @param to The final time step for numerical calculation of the wave speed,
#'   where `from` \eqn{<} `to` \eqn{\leq} `iterations`.*
#' @param threshold The population density threshold for the wave edge.*
#' @param sp The species for which to compute the wave speed (1 or 2). Ignored
#'   for single-species models.
#'
#' @details
#' `wave_speed()` is a generic function with methods defined for the following
#' classes: `ecowave_sim_IDE`.
#'
#' The analytical solution returned by `method = "analytical"` is only
#' implemented for select combinations of population growth models and dispersal
#' kernels at present.
#'
#' For two-species models, `method = "analytical"` returns the single-species
#' solution (i.e., the wave speed that would be expected if the other species
#' were absent), whereas `method = "numerical"` returns the realized wave speed
#' calculated in the presence of the other species.
#'
#' *For `method = "numerical"` only.
#'
#' @returns For `method = "numerical"`, a numeric vector of length 2 whose
#'   elements correspond to the wave speeds of the left and right wave edges (in
#'   order). Here, positive wave speeds indicate that the wave edge is moving
#'   rightward, whereas negative wave speeds indicate that the wave edge is
#'   moving leftward. For `method = "analytical"`, a non-negative numeric vector
#'   of length 1 corresponding to the analytical solution for the wave speed.
#' @seealso [simulate_IDE()]
#' @export
#'
#' @examples
wave_speed <- function(x, ...) {
  UseMethod("wave_speed")
}

#' @rdname wave_speed
#' @export
wave_speed.ecowave_sim_IDE <- function(
    x,
    method = "numerical",
    from = NULL,
    to = NULL,
    threshold = 0.05,
    sp = NULL,
    ...
) {
  checkmate::assert_choice(method, choices = c("numerical", "analytical"))

  n_sp <- x$model$n_sp
  if (n_sp == 1) {
    sp <- 1
  } else {
    checkmate::assert_choice(sp, choices = c(1, 2))
  }

  if (method == "numerical") {
    checkmate::assert_integerish(
      from,
      lower = 0,
      upper = x$config$iterations - 1,
      len = 1
    )

    checkmate::assert_integerish(
      to,
      lower = from + 1,
      upper = x$config$iterations,
      len = 1
    )

    checkmate::assert_numeric(threshold, lower = 0, len = 1)

    # Identify wave edges
    x1 <- range(which(x$results[[sp]][from + 1, ] > threshold))
    x2 <- range(which(x$results[[sp]][to + 1, ] > threshold))

    # Calculate wave speeds
    interval <- x$domain$interval
    v <- (x2 - x1)*interval/(to - from)
  } else {
    stop("Analytical solution has not been implemented.")
  }

  v
}
