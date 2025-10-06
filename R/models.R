#' Population growth models
#'
#' @param n_sp The number of species to be included in the model (1 or 2).
#'
#' @details
#' Models are described in the order listed above:
#'
#' @returns An object of class `ecowave_model`.
#' @seealso [ecowave_model()]
#' @name ecowave_models
#'
#' @examples
#' # Get single- or two-species versions of a model
#' beverton_holt(1)
#' beverton_holt(2)
NULL

#' @rdname ecowave_models
#'
#' @details
#' ## Beverton-Holt model
#'
#' Single-species model:
#'
#' \eqn{N_{t+1} = \lambda N_t / (1 + \alpha N_t)}
#'
#' Two-species model:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / (1 + \alpha_{11} N_{1,t} + \alpha_{12} N_{2,t}) \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / (1 + \alpha_{21} N_{1,t} + \alpha_{22} N_{2,t})
#' }
#'
#' @export
beverton_holt <- function(n_sp) {
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  if (n_sp == 1) {
    ecowave_model_1sp(
      N = lambda * N / (1 + alpha * N),
      params = list(lambda = 1.25, alpha = 0.1),
      id = "beverton_holt"
    )
  } else {
    ecowave_model_2sp(
      N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2),
      N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1
      ),
      id = "beverton_holt"
    )
  }
}

#' @rdname ecowave_models
#'
#' @details
#' ## Beverton-Holt model (alternative parameterization)
#'
#' Single-species model:
#'
#' \eqn{N_{t+1} = \lambda N_t / (1 + \beta N_t)}
#'
#' Two-species model:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} / [1 + \beta_1 (N_{1,t} + \alpha_1 N_{2,t})] \\
#' N_{2,t+1} = \lambda_2 N_{2,t} / [1 + \beta_2 (\alpha_2 N_{1,t} + N_{2,t})]
#' }
#'
#' @export
beverton_holt_alt <- function(n_sp) {
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  if (n_sp == 1) {
    ecowave_model_1sp(
      N = lambda * N / (1 + beta * N),
      params = list(lambda = 1.25, beta = 0.1),
      id = "beverton_holt_alt"
    )
  } else {
    ecowave_model_2sp(
      N1 = lambda1 * N1 / (1 + beta1 * (N1 + alpha1 * N2)),
      N2 = lambda2 * N2 / (1 + beta2 * (alpha2 * N1 + N2)),
      params = list(
        lambda1 = 1.25, beta1 = 0.1, alpha1 = 0.95,
        lambda2 = 1.25, beta2 = 0.1, alpha2 = 1.05
      ),
      id = "beverton_holt_alt"
    )
  }
}

#' @rdname ecowave_models
#'
#' @details
#' ## Ricker model
#'
#' Single-species model:
#'
#' \eqn{N_{t+1} = \lambda N_t e^{-\alpha N_t}}
#'
#' Two-species model:
#'
#' \eqn{
#' N_{1,t+1} = \lambda_1 N_{1,t} e^{-\alpha_{11} N_{1,t} - \alpha_{12} N_{2,t}} \\
#' N_{2,t+1} = \lambda_2 N_{2,t} e^{-\alpha_{21} N_{1,t} - \alpha_{22} N_{2,t}}
#' }
#'
#' @export
ricker <- function(n_sp) {
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  if (n_sp == 1) {
    ecowave_model_1sp(
      N = lambda * N * exp(-alpha * N),
      params = list(lambda = 1.25, alpha = 0.1),
      id = "ricker"
    )
  } else {
    ecowave_model_2sp(
      N1 = lambda1 * N1 * exp(-alpha11 * N1 - alpha12 * N2),
      N2 = lambda2 * N2 * exp(-alpha21 * N1 - alpha22 * N2),
      params = list(
        lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095,
        lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1
      ),
      id = "ricker"
    )
  }
}

#' Create a population growth model
#'
#' @param N An expression for population density.
#' @param N1 An expression for population density of species 1.
#' @param N2 An expression for population density of species 2.
#' @param params A named list of default parameter values.
#' @param n_sp The number of species in the model (1 or 2).
#' @param id An optional name for the model.
#'
#' @details
#' For single-species models, the expression supplied to `N` must contain the
#' variable `N`, which represents population density. For two-species models,
#' the expressions supplied to `N1` and `N2` must together contain the variables
#' `N1` and `N2`, which represent the population densities of species 1 and
#' species 2, respectively.
#'
#' @returns An object of class `ecowave_model`.
#' @seealso [ecowave_models]
#' @export
#'
#' @examples
#' # Geometric growth model
#' geometric <- ecowave_model(
#'   N = lambda * N,
#'   params = list(lambda = 1.25),
#'   n_sp = 1
#' )
#'
#' # or equivalently:
#' geometric <- ecowave_model_1sp(
#'   N = lambda * N,
#'   params = list(lambda = 1.25)
#' )
#'
#' # Generalized Beverton-Holt model
#' beverton_holt_generalized <- ecowave_model(
#'   N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2)^theta1,
#'   N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2)^theta2,
#'   params = list(
#'     lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095, theta1 = 2,
#'     lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1, theta2 = 2
#'   ),
#'   n_sp = 2
#' )
#'
#' # or equivalently:
#' beverton_holt_generalized <- ecowave_model_2sp(
#'   N1 = lambda1 * N1 / (1 + alpha11 * N1 + alpha12 * N2)^theta1,
#'   N2 = lambda2 * N2 / (1 + alpha21 * N1 + alpha22 * N2)^theta2,
#'   params = list(
#'     lambda1 = 1.25, alpha11 = 0.1, alpha12 = 0.095, theta1 = 2,
#'     lambda2 = 1.25, alpha21 = 0.105, alpha22 = 0.1, theta2 = 2
#'   )
#' )
ecowave_model <- function(N = NULL,
                          N1 = NULL,
                          N2 = NULL,
                          params,
                          n_sp,
                          id = NULL) {
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  if (n_sp == 1) {
    expr <- substitute(N)
    checkmate::assert_false(is.null(expr), .var.name = "is.null(N)")

    x <- list(N = expr)

    validate_ecowave_model(
      new_ecowave_model(x, params = params, n_sp = 1, id = id)
    )
  } else {
    expr1 <- substitute(N1)
    checkmate::assert_false(is.null(expr1), .var.name = "is.null(N1)")

    expr2 <- substitute(N2)
    checkmate::assert_false(is.null(expr2), .var.name = "is.null(N2)")

    x <- list(N1 = expr1, N2 = expr2)

    validate_ecowave_model(
      new_ecowave_model(x, params = params, n_sp = 2, id = id)
    )
  }
}

#' @rdname ecowave_model
#' @export
ecowave_model_1sp <- function(N, params, id = NULL) {
  checkmate::assert_false(missing(N))

  x <- list(N = substitute(N))

  validate_ecowave_model(
    new_ecowave_model(x, params = params, n_sp = 1, id = id)
  )
}

#' @rdname ecowave_model
#' @export
ecowave_model_2sp <- function(N1, N2, params, id = NULL) {
  checkmate::assert_false(missing(N1))
  checkmate::assert_false(missing(N2))

  x <- list(N1 = substitute(N1), N2 = substitute(N2))

  validate_ecowave_model(
    new_ecowave_model(x, params = params, n_sp = 2, id = id)
  )
}

#' Construct an object of class `ecowave_model`
#'
#' @param x A named list of expressions that define the model.
#' @inheritParams ecowave_model
#'
#' @returns An object of class `ecowave_model`.
#' @noRd
new_ecowave_model <- function(x = list(),
                              params = list(),
                              n_sp = numeric(),
                              id = character()) {
  checkmate::assert_list(x, types = "call")
  checkmate::assert_list(params, types = "numeric")
  checkmate::assert_numeric(n_sp)
  checkmate::assert_character(id, null.ok = TRUE)

  structure(
    x,
    class = c("ecowave_model", "list"),
    params = params,
    n_sp = n_sp,
    id = id
  )
}

#' Validate an object of class `ecowave_model`
#'
#' @param x An object of class `ecowave_model`.
#'
#' @returns `x`, if valid.
#' @noRd
validate_ecowave_model <- function(x) {
  n_sp <- attr(x, "n_sp")
  checkmate::assert_choice(n_sp, choices = c(1, 2))

  checkmate::assert_list(x, types = "call", len = n_sp)

  lhs <- if (n_sp == 1) "N" else c("N1", "N2")
  checkmate::assert_names(
    names(x),
    type = "unique",
    identical.to = lhs
  )

  params <- attr(x, "params")
  checkmate::assert_list(params, types = "numeric", names = "unique")

  vars <- unique(unlist(lapply(x, all.vars), use.names = FALSE))
  checkmate::assert_names(
    c(names(params), lhs),
    type = "unique",
    permutation.of = vars
  )

  len_params <- unlist(lapply(params, length), use.names = FALSE)
  checkmate::assert_true(all(len_params %in% c(1, max(len_params))))

  id <- attr(x, "id")
  checkmate::assert_string(id, null.ok = TRUE)

  x
}

#' Print method for class `ecowave_model`
#'
#' @param x An object of class `ecowave_model`.
#' @param ... Other potential arguments.
#'
#' @seealso [ecowave_models], [ecowave_model()]
#' @export
print.ecowave_model <- function(x, ...) {
  if (length(x) > 0) {
    cat(paste(names(x), "=", lapply(x, deparse), collapse = "\n"), "\n")
  } else {
    print.default(x)
  }

  invisible(x)
}
