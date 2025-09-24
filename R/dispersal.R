#' Compute dispersal probabilities
#'
#' @param d A vector of distances over which to compute dispersal probabilities.
#' @param params A named list of parameter values.
#' @param kernel An object of class `ecowave_kernel`.
#'
#' @returns A vector representing a discretized dispersal kernel (i.e., the
#' standardized probability densities of dispersal) over distances `d`.
#' @export
#'
#' @examples
#' d <- seq(-5, 5, by = 0.1)
#' params <- list(sd = 1)
#' dispersal(d = d, params = params, kernel = normal())
dispersal <- function(d, params = list(), kernel) {
  checkmate::assert_class(kernel, classes = "ecowave_kernel")

  checkmate::assert_numeric(d)

  checkmate::assert_vector(d, strict = TRUE)

  checkmate::assert_list(
    params,
    types = "numeric",
    len = length(attr(kernel, "params"))
  )

  if (length(params) > 0) {
    checkmate::assert_names(
      names(params),
      type = "unique",
      permutation.of = names(attr(kernel, "params"))
    )
  }

  len_d <- length(d)
  len_params <- unlist(lapply(params, length), use.names = FALSE)
  checkmate::assert_true(all(len_params %in% c(1, len_d)))

  k <- eval(kernel, c(list(x = d), params))
  k/sum(k)
}
