ecotone_states <- function(x,
                           groups = NULL,
                           reduce = FALSE,
                           ymin = 0,
                           ymax = Inf,
                           at = 0.5,
                           silent = FALSE) {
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

  # Compute occurrence of system(s)
  yg_lgl <- lapply(yg, \(yi) {
    yi_lgl <- lapply(names(yi), \(j) yi[[j]] > ymin[[j]] & yi[[j]] < ymax[[j]])
    Reduce(`&`, yi_lgl)
  })

  # Compute occurrence of ecotone(s)
  y_lgl <- Reduce(`&`, yg_lgl)

  # at must be a numeric vector with unique elements between 0 and 1
  at <- at %||% numeric()
  checkmate::assert_numeric(at, lower = 0, upper = 1, unique = TRUE)
  checkmate::assert_true(all(at > 0))
  checkmate::assert_true(all(at < 1))
  at <- c(0, at, 1)

  # Identify locations at each time point
  locs <- apply(y_lgl, 1, \(yi) {
    # Identify runs of TRUE (in ecotone) or FALSE (not in ecotone)
    runs <- rle(yi)
    to <- cumsum(runs$lengths)
    from <- to - runs$lengths + 1

    # Identify left- and right-most indices of ecotone(s)
    left <- from[runs$values]
    right <- to[runs$values]

    # Identify left- and right-most locations of ecotone(s)
    x0 <- x$x[left]
    x1 <- x$x[right]

    # Count the number of ecotones
    n <- sum(runs$values)

    # Denote locations as NA when there are no ecotones
    if (n == 0) {
      x0 <- NA
      x1 <- NA
    }

    # Compute locations at specified fractions
    xp <- sapply(at, \(p) x0 + p * (x1 - x0))
  },
  simplify = FALSE
  )

  # Prepare data frames for each time point
  dfs <- lapply(1:length(locs), \(i) {
    # Extract locations as an ecotones x locations matrix
    li <- locs[[i]]
    if (!is.matrix(li)) {
      li <- t(li)
    }

    # Convert matrix to a data frame
    li <- as.data.frame(li)
    names(li) <- paste0("x", at)

    # Construct data frame of metadata
    df <- data.frame(t = i - 1, n = nrow(li), id = 1:nrow(li))

    # Bind locations to metadata
    df <- cbind(df, li)

    # Compute ecotone width
    df$w <- df$x1 - df$x0

    df
  })

  # Combine data frames across time points
  out <- do.call(rbind, dfs)

  # silent must be logical of length 1
  checkmate::assert_logical(silent, any.missing = FALSE, len = 1)

  # Report the number of ecotones found
  if (!silent) {
    message(max(out$n), " ecotone(s) found")
  }

  out
}
