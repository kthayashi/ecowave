new_ecowave_model <- function(x = list(), params = list()) {
  checkmate::assert_list(x, types = "call")
  checkmate::assert_list(params, types = "numeric")

  structure(x, class = c("ecowave_model", "list"), params = params)
}

validate_ecowave_model <- function(x) {
  checkmate::assert_list(x, len = 2)
  checkmate::assert_names(names(x), identical.to = c("N1", "N2"))

  params <- names(attr(x, "params"))
  vars <- unique(c(sapply(x, all.vars)))
  checkmate::assert_names(c("N", params), permutation.of = vars)

  x
}

ecowave_model <- function(N1, N2, params = list()) {
  checkmate::assert_false(missing(N1))
  checkmate::assert_false(missing(N2))

  x <- list(N1 = substitute(N1), N2 = substitute(N2))
  validate_ecowave_model(new_ecowave_model(x, params = params))
}

beverton_holt <- function() {
  ecowave_model(
    N1 = N[1]*lambda[1]/(1 + alpha[1]*N[1] + alpha[3]*N[2]),
    N2 = N[2]*lambda[2]/(1 + alpha[2]*N[1] + alpha[4]*N[2]),
    params = list(lambda = rep(0, 2), alpha = matrix(0, nrow = 2, ncol = 2))
  )
}
