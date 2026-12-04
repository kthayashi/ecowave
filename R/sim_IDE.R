#' Simulate an integrodifference equation (IDE)
#'
#' @param model
#' An object of class `ecowave_model`.
#'
#' @param kernel
#' An object of class `ecowave_kernel` or a named list of `ecowave_kernel`
#' objects.
#'
#' @param params_model
#' An optional named list of parameter values for `model`.
#'
#' @param params_kernel
#' An optional named list of parameter values for `kernel` or a named list of
#' parameter value lists.
#'
#' @param diam
#' The diameter of the spatial domain.
#'
#' @param nodes
#' The number of nodes that comprise the spatial domain.
#'
#' @param init
#' A named list of initial population densities.
#'
#' @param iter
#' The number of simulation iterations to run.
#'
#' @details
#' When `model` is a system with two or more species, `kernel` and
#' `params_kernel` can be specified for each species by supplying a named list
#' of the corresponding components, where names must match the state variable
#' names as defined in the LHS of the model expressions. If a single component
#' is specified as-is (i.e., not as a named list of components), it will be
#' captured in a list and recycled for all species.
#'
#' The spatial domain is one-dimensional and symmetric around 0 with a diameter
#' specified by `diam` (in arbitrary units), such that the domain is defined
#' over the interval \[`-diam/2`, `diam/2`\]. The domain is comprised of evenly
#' spaced nodes, the number of which is specified by `nodes`. `nodes` must be
#' an odd number to ensure that the midpoint of the domain is 0. The domain is
#' initialized by elements of `init`, where names must match the state variable
#' names as defined in the LHS of the model expressions. Boundaries are assumed
#' to be absorbing, such that individuals that disperse beyond the edges of the
#' domain are lost from the system.
#'
#' @returns An object of class `ecowave_sim_IDE`.
#' @export
#'
#' @seealso
#' Population growth models: [ecowave_model()], [ecowave_models]
#'
#' Dispersal kernels: [ecowave_kernel()], [ecowave_kernels]
#'
#' Class: [ecowave_sim_IDE]
#'
#' @examples
#' # Single-species simulation with default parameters
#' sim1 <- sim_IDE(model = beverton_holt(1), kernel = normal())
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
#' sim2 <- sim_IDE(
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
#' sim3 <- sim_IDE(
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
#' sim4 <- sim_IDE(model = beverton_holt(2), kernel = normal())
#' print(sim4)
#' plot(sim4, t = c(40, 50, 60), legend = TRUE)
#' wave_speed(sim4, from = 50, to = 60, sp = 1)
#' wave_speed(sim4, from = 50, to = 60, sp = 2)
#'
#'
#' # Two-species simulation with custom parameters
#' # Dispersal kernel parameters can be specified for each species
#' sim5 <- sim_IDE(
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
#' sim6 <- sim_IDE(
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
sim_IDE <- function(model,
                    kernel,
                    params_model = NULL,
                    params_kernel = NULL,
                    diam,
                    nodes,
                    init,
                    iter = 100) {
  # model must be an object of class ecowave_model
  checkmate::assert_class(model, classes = "ecowave_model")

  # Extract info about state variables
  states <- names(model$exprs)
  names(states) <- states
  n_states <- length(states)

  # kernel must be an object of class ecowave_kernel or list
  checkmate::assert_class(kernel, classes = c("ecowave_kernel", "list"))

  # Capture ecowave_kernel in a list
  if (is.ecowave_kernel(kernel)) {
    kernel <- lapply(states, \(x) kernel)
  }

  # kernel must be a named list of ecowave_kernel objects
  # kernel must also have the same length as states
  checkmate::assert_list(
    kernel,
    types = "ecowave_kernel",
    len = n_states,
    names = "strict"
  )

  # Names of kernel must match states
  checkmate::assert_permutation(names(kernel), states, na.ok = FALSE)

  # params_model must be a named list
  params_model <- params_model %||% list()
  checkmate::assert_list(params_model, names = "strict")

  # Modify model parameters as specified in params_model
  model <- modify_params(model, val = params_model)

  # params_kernel must be a named list
  params_kernel <- params_kernel %||% list()
  checkmate::assert_list(params_kernel, names = "strict")

  # Capture params_kernel in a list
  kernel_vars <- unique(unlist(lapply(kernel, \(x) all.vars(x$expr[[1]]))))
  if (all(names(params_kernel) %in% kernel_vars)) {
    params_kernel <- lapply(states, \(x) params_kernel)
  }

  # params_kernel must be a named list of lists
  # params_kernel must also have the same length as states
  checkmate::assert_list(
    params_kernel,
    types = "list",
    len = n_states,
    names = "strict"
  )

  # Names of params_kernel must match states
  checkmate::assert_permutation(names(params_kernel), states, na.ok = FALSE)

  # Modify kernel parameters as specified in params_kernel
  kernel <- lapply(
    states,
    \(x) modify_params(kernel[[x]], val = params_kernel[[x]])
  )

  # diam must be a positive number
  checkmate::assert_number(diam, lower = .Machine$double.eps^0.5)

  # nodes must be a positive integer
  checkmate::assert_integerish(nodes, lower = 1, any.missing = FALSE, len = 1)

  # nodes must be an odd number (i.e., indivisible by two)
  checkmate::assert_true(nodes %% 2 > 0)

  # init must be a named list of numeric elements
  # init must also have the same length as states
  checkmate::assert_list(
    init,
    types = "numeric",
    len = n_states,
    names = "strict"
  )

  # Names of init must match states
  checkmate::assert_permutation(names(init), states, na.ok = FALSE)

  # All elements of init must have the same length as the number of nodes
  checkmate::assert_true({
    len_init <- sapply(init, length)
    all(len_init == nodes)
  })

  # iter must be a positive integer
  checkmate::assert_integerish(iter, lower = 1, any.missing = FALSE, len = 1)

  # Prepare potential dispersal distances (including beyond the domain)
  d <- seq(-diam, diam, length.out = 2 * nodes - 1)

  # Compute dispersal probabilities
  K <- lapply(states, \(x) dispersal(d, kernel = kernel[[x]]))

  # Initialize population matrices
  y <- lapply(states, \(x) {
    mat <- matrix(NA, nrow = iter + 1, ncol = nodes)
    mat[1, ] <- init[[x]]
    mat
  })

  # Loop through iterations to simulate the IDE
  for (i in 1:iter) {
    # Retrieve population densities
    N <- lapply(states, \(x) y[[x]][i, ])

    # Compute population growth
    G <- growth(N, model = model)

    # Apply dispersal
    GK <- lapply(states, \(x) convolve_IDE(G[[x]], K[[x]]))

    # Update population densities
    for (j in states) {
      y[[j]][i + 1, ] <- GK[[j]]
    }
  }

  # Prepare spatial grid
  x <- seq(-diam / 2, diam / 2, length.out = nodes)

  # Construct output
  ecowave_sim_IDE(
    x = x,
    y = y,
    model = model,
    kernel = kernel,
    args = list(
      diam = diam,
      nodes = nodes,
      init = init,
      iter = iter
    )
  )
}

#' Compute a convolution of the growth function and dispersal kernel
#'
#' @param G A numeric vector of population densities.
#' @param K A numeric vector of dispersal probabilities.
#'
#' @returns A numeric vector of population densities after applying dispersal.
#' @noRd
convolve_IDE <- function(G, K) {
  # G must be a non-empty numeric vector
  checkmate::assert_numeric(G, min.len = 1)

  # K must be a numeric vector compatible with an open convolution (i.e., it
  # must represent all possible displacements between pairs of nodes)
  nodes <- length(G)
  checkmate::assert_numeric(K, len = 2 * nodes - 1)

  # Simulate dispersal by computing the convolution of population densities (G)
  # and dispersal probabilities (K). Applying rev() to K should not be strictly
  # necessary for our use case as long as the dispersal kernel is symmetric.
  conv <- stats::convolve(G, rev(K), type = "open")

  # Extract the middle sub-vector of the convolution corresponding to the
  # population vector in the focal domain after applying dispersal. Population
  # overflow beyond the domain is absorbed.
  GK <- conv[nodes:(2 * nodes - 1)]

  # Handle floating negative numbers as 0s
  GK <- pmax(GK, 0)

  GK
}
