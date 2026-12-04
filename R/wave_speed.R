# #' Compute the traveling wave speed for an IDE
# #'
# #' @param x An object of class `ecowave_sim_IDE`.
# #' @param ... Other potential arguments.
# #' @param method Compute wave speed with:
# #'   * `"numerical"`: numerical simulation results (the default).
# #'   * `"analytical"`: the analytical solution (if available).
# #' @param from The initial time step for numerical calculation of wave speed.*
# #' @param to The final time step for numerical calculation of wave speed.*
# #' @param threshold The population density threshold for the wave edge.*
# #' @param buffer The number of nodes by which the wave edge must be separated
# #'   from the edge of the spatial domain when calculating wave speed. If the
# #'   wave edge is within or equal to `buffer` number of nodes from the domain
# #'   edge, wave speed for the corresponding wave edge is returned as `NA`.
# #'   Default is 0; increase to help reduce risk of unintended edge effects, or
# #'   set to `NULL` to turn off this behavior.*
# #' @param sp The species for which to compute wave speed (1 or 2). Ignored for
# #'   single-species models.
# #'
# #' @details
# #' `wave_speed()` is a generic function with methods defined for the following
# #' classes: `ecowave_sim_IDE`.
# #'
# #' The analytical solution returned by `method = "analytical"` is only
# #' implemented for select combinations of population growth models and dispersal
# #' kernels at present.
# #'
# #' For two-species models, `method = "analytical"` returns the single-species
# #' solution (i.e., the wave speed that would be expected if the other species
# #' were absent), whereas `method = "numerical"` returns the realized wave speed
# #' calculated in the presence of the other species.
# #'
# #' *For `method = "numerical"` only.
# #'
# #' @returns
# #' For `method = "numerical"`, a numeric vector of length 2 whose elements
# #' correspond to the wave speeds of the left and right wave edges (in order).
# #' Here, positive values indicate that the wave edge is moving rightward,
# #' whereas negative values indicate that the wave edge is moving leftward. See
# #' also argument `buffer`.
# #'
# #' For `method = "analytical"`, a non-negative numeric vector of length 1
# #' corresponding to the analytical solution for the asymptotic wave speed.
# #'
# #' @seealso [sim_IDE()]
# #' @export
# #'
# #' @inherit sim_IDE examples
# wave_speed <- function(x, ...) {
#   UseMethod("wave_speed")
# }
#
# #' @rdname wave_speed
# #' @export
# wave_speed.ecowave_sim_IDE <- function(x,
#                                        method = "numerical",
#                                        from = NULL,
#                                        to = NULL,
#                                        threshold = 0.05,
#                                        buffer = 0,
#                                        sp = NULL,
#                                        ...) {
#   checkmate::assert_choice(method, choices = c("numerical", "analytical"))
#
#   n_sp <- x$model$n_sp
#   if (n_sp == 1) {
#     sp <- 1
#   } else {
#     checkmate::assert_choice(sp, choices = c(1, 2))
#   }
#
#   if (method == "numerical") {
#     iterations <- x$config$iterations
#     checkmate::assert_integerish(
#       from,
#       lower = 0,
#       upper = iterations - 1,
#       len = 1
#     )
#
#     checkmate::assert_integerish(
#       to,
#       lower = from + 1,
#       upper = iterations,
#       len = 1
#     )
#
#     checkmate::assert_numeric(threshold, lower = 0, len = 1)
#
#     # Identify wave edges
#     results <- x$results
#     x1 <- range(which(results[[sp]][from + 1, ] > threshold))
#     x2 <- range(which(results[[sp]][to + 1, ] > threshold))
#
#     # Calculate wave speeds
#     interval <- x$domain$interval
#     ws <- (x2 - x1) * interval / (to - from)
#
#     # Buffer against edge effects
#     if (!is.null(buffer)) {
#       nodes <- x$domain$nodes
#       checkmate::assert_integerish(buffer, lower = 0, upper = nodes, len = 1)
#
#       # Calculate distances (in nodes) from wave edges to domain edges
#       xlim <- c(1, nodes)
#       d1 <- abs(xlim - x1)
#       d2 <- abs(xlim - x2)
#
#       # For each wave edge, replace its wave speed with NA if the wave edge is
#       # within or equal to buffer number of nodes from the domain edge
#       for (i in 1:length(ws)) {
#         ws[i] <- ifelse(any(c(d1[i], d2[i]) <= buffer), NA, ws[i])
#       }
#     }
#   } else {
#     stop("Analytical solution has not been implemented.")
#   }
#
#   ws
# }
