ecotone_states <- function(x,
                           groups = NULL,
                           reduce = FALSE,
                           ymin = 0,
                           ymax = Inf) {
  # x must be an object of class ecowave_sim
  checkmate::assert_class(x, classes = "ecowave_sim")

  # Extract info about population variables (referred to as state variables
  # elsewhere, renamed here to avoid confusion with ecotone states)
  popvars <- names(x$y)
  names(popvars) <- popvars

  # groups must be a named list of character vectors
  # groups must also have exactly one or two unique elements
  groups <- groups %||% as.list(popvars)
  checkmate::assert_list(
    groups,
    types = "character",
    min.len = 1,
    max.len = 2,
    unique = TRUE,
    names = "strict"
  )

  # Validate elements of each group
  for (i in names(groups)) {
    # All group elements must be unique, non-empty character strings
    checkmate::assert_character(
      groups[[i]],
      any.missing = FALSE,
      min.len = 1,
      unique = TRUE,
      .var.name = paste0("groups[[\"", i, "\"]]")
    )

    # All group elements must be population variables
    checkmate::assert_subset(
      groups[[i]],
      popvars,
      .var.name = paste0("groups[[\"", i, "\"]]")
    )
  }

  # Extract population densities by group
  yg <- lapply(groups, \(i) x$y[i])

  # reduce must be logical of length 1
  checkmate::assert_logical(reduce, any.missing = FALSE, len = 1)

  # If specified, reduce population densities by group via summation
  if (reduce) {
    yg <- lapply(yg, \(x) Reduce(`+`, x))
    yg <- lapply(names(groups), \(x) yg[x])
    names(yg) <- names(groups)
  }

  # Extract info about system variables
  sysvars <- unique(unlist(lapply(yg, names)))
  names(sysvars) <- sysvars

  # Capture numeric ymin in a list
  if (is.numeric(ymin)) {
    ymin <- lapply(sysvars, \(x) ymin)
  }

  # ymin must now be a named list of numeric elements
  # ymin must also have the same length as sysvars
  checkmate::assert_list(
    ymin,
    types = "numeric",
    len = length(sysvars),
    names = "strict"
  )

  # Names of ymin must match sysvars
  checkmate::assert_permutation(names(ymin), sysvars, na.ok = FALSE)

  # Validate elements of ymin
  for (i in sysvars) {
    # Each element of ymin must be non-negative number
    checkmate::assert_number(
      ymin[[i]],
      lower = 0,
      .var.name = paste0("ymin[[\"", i, "\"]]")
    )
  }

  # Capture numeric ymax in a list
  if (is.numeric(ymax)) {
    ymax <- lapply(sysvars, \(x) ymax)
  }

  # ymax must now be a named list of numeric elements
  # ymax must also have the same length as sysvars
  checkmate::assert_list(
    ymax,
    types = "numeric",
    len = length(sysvars),
    names = "strict"
  )

  # Names of ymax must match sysvars
  checkmate::assert_permutation(names(ymax), sysvars, na.ok = FALSE)

  # Validate elements of ymax
  for (i in sysvars) {
    # Each element of ymax must be a non-negative number
    checkmate::assert_number(
      ymax[[i]],
      lower = 0,
      .var.name = paste0("ymax[[\"", i, "\"]]")
    )

    # Each element of ymax must also be greater than the corresponding ymin
    checkmate::assert_true(
      ymax[[i]] > ymin[[i]],
      .var.name = paste0("ymax[[\"", i, "\"]] > ymin[[\"", i, "\"]]")
    )
  }



}
