#' Simulate an integrodifference equation
#'
#' @param model An object of class `ecowave_model`.
#' @param kernel An object of class `ecowave_kernel`.
#' @param params_model A named list of parameter values for `model`.
#' @param params_kernel A named list of parameter values for `kernel`.
#' @param diameter The length of the spatial domain.
#' @param nodes The number of nodes that comprise the spatial domain.
#' @param init A numeric vector of initial population densities.
#' @param iterations The number of iterations for which to run the simulation.
#' @param threshold The population density threshold below which becomes zero.
#' @param kernel_sp1 An object of class `ecowave_kernel` for species 1.*
#' @param kernel_sp2 An object of class `ecowave_kernel` for species 2.*
#' @param params_kernel_sp1 A named list of parameter values for `kernel_sp1`.*
#' @param params_kernel_sp2 A named list of parameter values for `kernel_sp2`.*
#' @param init_sp1 A numeric vector of initial population densities for species 1.*
#' @param init_sp2 A numeric vector of initial population densities for species 2.*
#'
#' @details
#' If parameters for models or kernels are not supplied, default parameters
#' given by [params()] are used as explained for [growth()] and [dispersal()].
#'
#' `nodes` should be \eqn{2^k + 1}, where \eqn{k} is a positive integer. All
#' nodes are evenly spaced.
#'
#' `init` and `init_sp1` are used to populate the spatial domain from the
#' *leftmost* node, with the species assigned zero density for the remaining
#' nodes. `init_sp2` is used to populate the spatial domain from the *rightmost*
#' node (i.e., the rightmost node is assigned `init_sp2[1]`), with the species
#' assigned zero density for the remaining nodes.
#'
#' *For two-species models only.
#'
#' @returns An object of class `ecowave_sim_IDE`, which is a list that contains
#'   results and metadata for the simulation. Simulation results are accessible
#'   via `$results` and are provided as a named list of `(iterations + 1)`
#'   \eqn{\times} `nodes` matrices of population densities (`N` for
#'   single-species models; `N1` and `N2` for two-species models).
#'
#' @seealso
#' Population growth models: [ecowave_models], [ecowave_model()]
#'
#' Dispersal kernels: [ecowave_kernels], [ecowave_kernel()]
#'
#' Methods: [plot.ecowave_sim_IDE()], [wave_speed.ecowave_sim_IDE()]
#'
#' @export
#'
#' @examples
#' # Single-species simulation with default parameters
#' sim1 <- simulate_IDE(model = beverton_holt(1), kernel = normal())
#'
#' # Inspect simulation output
#' print(sim1)
#'
#' # Plot simulation results at select times
#' plot(sim1, t = c(40, 50, 60), legend = TRUE)
#'
#' # Compute numerical estimates of wave speed
#' wave_speed(sim1, from = 50, to = 60)
#'
#'
#' # Single-species simulation with custom parameters
#' sim2 <- simulate_IDE(
#'   model = beverton_holt(1),
#'   kernel = normal(),
#'   params_model = list(lambda = 2, alpha = 0.2),
#'   params_kernel = list(sd = 0.3)
#' )
#' print(sim2)
#' plot(sim2, t = c(40, 50, 60), legend = TRUE)
#' wave_speed(sim2, from = 50, to = 60)
#'
#'
#' # Customize the spatial domain and initial conditions
#' # Here, initialize the population around the center of the spatial domain
#' nodes <- 2^9 + 1
#' init1 <- rep(1, 5)
#' init0 <- rep(0, (nodes - length(init1)) / 2)
#' sim3 <- simulate_IDE(
#'   model = beverton_holt(1),
#'   kernel = normal(),
#'   params_model = list(lambda = 2, alpha = 0.2),
#'   params_kernel = list(sd = 0.3),
#'   diameter = 40,
#'   nodes = nodes,
#'   init = c(init0, init1, init0)
#' )
#' print(sim3)
#' plot(sim3, t = c(20, 30, 40), legend = TRUE)
#' wave_speed(sim3, from = 30, to = 40)
#'
#'
#' # Two-species simulation with default parameters
#' # Both species default to the same dispersal kernel
#' sim4 <- simulate_IDE(model = beverton_holt(2), kernel = normal())
#' print(sim4)
#' plot(sim4, t = c(40, 50, 60), legend = TRUE)
#' wave_speed(sim4, from = 50, to = 60, sp = 1)
#' wave_speed(sim4, from = 50, to = 60, sp = 2)
#'
#'
#' # Two-species simulation with custom parameters
#' # Dispersal kernel parameters can be specified for each species
#' sim5 <- simulate_IDE(
#'   model = beverton_holt(2),
#'   kernel = normal(),
#'   params_model = list(
#'     lambda1 = 2, alpha11 = 0.2, alpha12 = 0.2,
#'     lambda2 = 2, alpha21 = 0.1, alpha22 = 0.4
#'   ),
#'   params_kernel_sp1 = list(sd = 0.3),
#'   params_kernel_sp2 = list(sd = 0.6)
#' )
#' print(sim5)
#' plot(sim5, t = c(40, 50, 60), legend = TRUE)
#' wave_speed(sim5, from = 50, to = 60, sp = 1)
#' wave_speed(sim5, from = 50, to = 60, sp = 2)
#'
#'
#' # Alternatively, species can have different dispersal kernel functions
#' sim6 <- simulate_IDE(
#'   model = beverton_holt(2),
#'   kernel_sp1 = normal(),
#'   kernel_sp2 = exponential(),
#'   params_model = list(
#'     lambda1 = 2, alpha11 = 0.2, alpha12 = 0.2,
#'     lambda2 = 2, alpha21 = 0.1, alpha22 = 0.4
#'   ),
#'   params_kernel_sp1 = list(sd = 0.3),
#'   params_kernel_sp2 = list(rate = 3)
#' )
#' print(sim6)
#' plot(sim6, t = c(40, 50, 60), legend = TRUE)
#' wave_speed(sim6, from = 50, to = 60, sp = 1)
#' wave_speed(sim6, from = 50, to = 60, sp = 2)
simulate_IDE <- function(model,
                         kernel = NULL,
                         params_model = NULL,
                         params_kernel = NULL,
                         diameter = 50,
                         nodes = 2^10 + 1,
                         init = rep(1, 5),
                         iterations = 100,
                         threshold = .Machine$double.eps^0.5,
                         kernel_sp1 = kernel,
                         kernel_sp2 = kernel_sp1,
                         params_kernel_sp1 = params_kernel,
                         params_kernel_sp2 = params_kernel_sp1,
                         init_sp1 = init,
                         init_sp2 = init_sp1) {
  ##### Setup #####

  checkmate::assert_class(model, classes = "ecowave_model")
  checkmate::assert_numeric(diameter, lower = 0, len = 1)
  checkmate::assert_integerish(nodes, lower = 1, len = 1)
  checkmate::assert_integerish(iterations, lower = 1, len = 1)
  checkmate::assert_numeric(threshold, lower = 0, len = 1)

  # Prepare spatial domain
  radius <- diameter / 2
  interval <- diameter / (nodes - 1) # distance between nodes
  x <- seq(-radius, radius, length.out = nodes) # spatial grid
  d <- seq(-diameter, diameter, length.out = 2 * nodes - 1) # dispersal distances

  # Check the number of species to be simulated
  n_sp <- attr(model, "n_sp")

  ##### Single-species simulation #####

  if (n_sp == 1) {
    checkmate::assert_class(kernel, classes = "ecowave_kernel")
    checkmate::assert_numeric(init, lower = 0, min.len = 1, max.len = nodes)

    # Compute dispersal kernel
    K <- dispersal(d, kernel = kernel, params = params_kernel)

    # Initialize population matrix
    sim <- matrix(NA, nrow = iterations + 1, ncol = nodes)
    sim[1, ] <- 0
    sim[1, 1:length(init)] <- init

    # Loop through iterations to simulate the IDE
    for (i in 1:iterations) {
      # Get initial population density
      N <- sim[i, ]

      # Simulate population growth
      G <- growth(N, model = model, params = params_model)

      # Simulate dispersal
      GK <- convolve_IDE(G, K, nodes = nodes, threshold = threshold)

      # Record population density after applying growth and dispersal
      sim[i + 1, ] <- GK
    }

    # Prepare simulation results
    results <- list(N = sim)
  }

  ##### Two-species simulation #####

  if (n_sp == 2) {
    checkmate::assert_class(kernel_sp1, classes = "ecowave_kernel")
    checkmate::assert_class(kernel_sp2, classes = "ecowave_kernel")
    checkmate::assert_numeric(init_sp1, lower = 0, min.len = 1, max.len = nodes)
    checkmate::assert_numeric(init_sp2, lower = 0, min.len = 1, max.len = nodes)

    # Compute dispersal kernels
    K1 <- dispersal(d, kernel = kernel_sp1, params = params_kernel_sp1)
    K2 <- dispersal(d, kernel = kernel_sp2, params = params_kernel_sp2)
    K <- list(K1 = K1, K2 = K2)

    # Initialize population matrix for species 1
    sim1 <- matrix(NA, nrow = iterations + 1, ncol = nodes)
    sim1[1, ] <- 0
    sim1[1, 1:length(init_sp1)] <- init_sp1

    # Initialize population matrix for species 1
    sim2 <- matrix(NA, nrow = iterations + 1, ncol = nodes)
    sim2[1, ] <- 0
    sim2[1, (nodes - length(init_sp2) + 1):nodes] <- rev(init_sp2)

    # Loop through iterations to simulate the IDE
    for (i in 1:iterations) {
      # Get initial population density
      N <- list(N1 = sim1[i, ], N2 = sim2[i, ])

      # Simulate population growth
      G <- growth(N, model = model, params = params_model)

      # Simulate dispersal
      GK1 <- convolve_IDE(G[[1]], K[[1]], nodes = nodes, threshold = threshold)
      GK2 <- convolve_IDE(G[[2]], K[[2]], nodes = nodes, threshold = threshold)

      # Record population density after applying growth and dispersal
      sim1[i + 1, ] <- GK1
      sim2[i + 1, ] <- GK2
    }

    # Prepare simulation results
    results <- list(N1 = sim1, N2 = sim2)
  }

  ##### Prepare output #####

  out <- list()

  out$results <- results

  out$model <- mlist(model, params_model)

  out$kernel <- klist(kernel, params_kernel)
  out$kernel_sp1 <- klist(kernel_sp1, params_kernel_sp1)
  out$kernel_sp2 <- klist(kernel_sp2, params_kernel_sp2)

  out$domain <- list(
    diameter = diameter,
    radius = radius,
    nodes = nodes,
    interval = interval,
    x = x,
    d = d
  )

  out$config <- list(
    init = init,
    init_sp1 = init_sp1,
    init_sp2 = init_sp2,
    iterations = iterations,
    threshold = threshold
  )

  ecowave_sim_IDE(
    results = out$results,
    model = out$model,
    kernel = out$kernel,
    kernel_sp1 = out$kernel_sp1,
    kernel_sp2 = out$kernel_sp2,
    domain = out$domain,
    config = out$config
  )
}

#' Compute a convolution to simulate an IDE
#'
#' @param G An object returned by [growth()].
#' @param K An object returned by [dispersal()].
#' @inheritParams simulate_IDE
#'
#' @returns A vector of post-dispersal population densities.
#' @noRd
convolve_IDE <- function(G, K, nodes, threshold) {
  # Simulate dispersal by computing the convolution of the population vector
  # (G) and dispersal kernel (K). Applying rev() to K should not be strictly
  # necessary for our use case as long as the dispersal kernel is symmetric.
  conv <- stats::convolve(G, rev(K), type = "open")

  # Extract the middle sub-vector of the convolution corresponding to the
  # population vector after accounting for dispersal. Population overflow
  # beyond the focal domain is absorbed.
  GK <- conv[nodes:(2 * nodes - 1)]

  # Apply lower threshold on population density
  GK[GK < threshold] <- 0

  GK
}
