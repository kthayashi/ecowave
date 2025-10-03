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

#' Construct a list of model details
#'
#' @param model An object of class `ecowave_model`.
#' @param params A named list of parameter values or `NULL`.
#'
#' @returns A named list of model details.
#' @noRd
mlist <- function(model, params) {
  checkmate::assert_class(model, "ecowave_model", null.ok = TRUE)
  checkmate::assert_list(params, null.ok = TRUE)

  list(
    model = model,
    params = if (!is.null(model) & is.null(params)) params(model) else params,
    n_sp = attr(model, "n_sp"),
    id = attr(model, "id")
  )
}

#' Construct a list of kernel details
#'
#' @param kernel An object of class `ecowave_kernel`.
#' @inheritParams mlist
#'
#' @returns A named list of kernel details.
#' @noRd
klist <- function(kernel, params) {
  checkmate::assert_class(kernel, "ecowave_kernel", null.ok = TRUE)
  checkmate::assert_list(params, null.ok = TRUE)

  list(
    kernel = kernel,
    params = if (!is.null(kernel) & is.null(params)) params(kernel) else params,
    id = attr(kernel, "id")
  )
}
