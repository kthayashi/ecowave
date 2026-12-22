#' Analyze states and dynamics of ecotones
#'
#' @param x
#' For `ecotone_states()`, an object of class `ecowave_sim`.
#'
#' For `ecotone_dynamics()` and `ecotone_dynamics_asymptotic()`, a data frame as
#' returned by `ecotone_states()`.
#'
#' @param groups
#' An optional named list of species that define the system(s) for which to
#' compute ecotone states. May be of length 1 or 2, where names are the
#' systems and elements are character vectors of state variable names as
#' defined in the LHS of the model expressions. If `NULL` (the default), each
#' species is assumed to define its own system, which only works for one- and
#' two-species models.
#'
#' @param reduce
#' Logical: reduce dimensionality of systems with multiple species by computing
#' system-wide total population densities?
#'
#' @param ymin
#' The minimum population density threshold(s) for delineating ecotones. May be
#' a numeric vector of length 1 or a named list of said vectors, where names
#' must match the names of state variables (or systems when `reduce = TRUE`) to
#' which the thresholds apply.
#'
#' @param ymax
#' The maximum population density threshold(s) for delineating ecotones. May be
#' a numeric vector of length 1 or a named list of said vectors, where names
#' must match the names of state variables (or systems when `reduce = TRUE`) to
#' which the thresholds apply. Primarily relevant for one-species ecotones,
#' where `ymax` might be set to some value below the equilibrium population
#' density.
#'
#' @param at
#' A numeric vector of fractions at which to compute ecotone locations. Values
#' must be in (`0`, `1`). For example, `at = 0.5` (the default) computes the
#' location of the ecotone's center, in addition to both edges (i.e., `at = 0`
#' and `at = 1`, which are always computed). Set `at = NULL` to compute
#' locations for only the edges.
#'
#' @param buffer
#' A buffer for edges of the spatial domain. At each time point, ecotones whose
#' edges fall within any buffered region are flagged as such. For example, when
#' `buffer = 0` (the default), ecotones are flagged only when one or both of
#' their edges are located exactly at the edge(s) of the spatial domain.
#'
#' @param track
#' Logical: attempt to track unique ecotone identities?
#'
#' @param messages
#' Logical: show messages produced by this function?
#'
#' @param warnings
#' Logical: show warnings produced by this function?
#'
#' @param ...
#' Other potential arguments.
#'
#' @param n
#' The minimum number of subsequent values to compare against in testing for
#' (approximately) asymptotic values.
#'
#' @param warmup
#' The number of time steps at the start of each ecotone to ignore in testing
#' for (approximately) asymptotic values.
#'
#' @param dx
#' The step size within which values are considered to be (approximately)
#' asymptotic. This should generally be the distance between nodes in the
#' spatial domain, which is provided as an attribute of the same name in data
#' frames returned by `ecotone_states()`.
#'
#' @param tol
#' A tolerance threshold added to `dx` in testing for (approximately) asymptotic
#' values.
#'
#' @details
#' Ecotones are defined here as any continuous series of nodes for which all
#' systems (and their constituent species as defined in `groups`) have
#' population densities greater than `ymin` and less than `ymax`. Alternatively,
#' ecotones can be delineated in terms of system-wide total population densities
#' by setting `reduce = TRUE`. For one-species ecotones, in which an opposing
#' system is not explicitly considered, `ymax` can be adjusted (e.g., set to
#' some value below the equilibrium population density) to avoid classifying the
#' entire system as an ecotone. Multiple ecotones are possible at any given time
#' point and are recorded with different IDs.
#'
#' System names in `groups` can be arbitrary, in the sense that they are not
#' carried through to results, and can technically be omitted in many cases.
#' However, when `reduce = TRUE`, system names in `groups` must match those in
#' `ymin` and/or `ymax` (when these are provided as named lists).
#'
#' When `track = FALSE`, ecotone IDs are assigned as `1`, `2`, ... from left to
#' right across the spatial domain within each time point. Set `track = TRUE`
#' (the default) to implement an algorithm that attempts to track unique ecotone
#' identities across time points. Specifically, ecotone IDs are matched from one
#' time point to the next based on minimizing the sum of distances between
#' corresponding edges. New ecotones for which a parent does not exist in the
#' previous time point, or whose candidate parent has a closer match, are
#' assigned new IDs. Ecotones can also disappear, in which case their IDs are
#' not reused for any new ecotones that subsequently emerge. This algorithm
#' should be most reliable when the temporal and spatial resolutions of the
#' simulation are fine relative to the rates of population spread. The
#' [internal function][track_ecotones()] that implements this algorithm can take
#' arguments via `...`.
#'
#' `ecotone_dynamics()` and `ecotone_dynamics_asymptotic()` compute dynamics
#' within each ecotone ID. That is, they expect states to have been computed
#' with `track = TRUE`. Alternatively (or in addition), manually confirm that
#' ecotone IDs uniquely identify ecotones, or that only one ecotone exists.
#'
#' @returns
#' `ecotone_states()` returns a data frame with the following columns:
#'
#' * __t__: Time points from `0` to `iter`, where `iter` is the number of
#' simulation iterations as recorded in `x`.
#'
#' * __n__: The number of ecotones found at each time point.
#'
#' * __id__: The IDs of ecotones, either within time points (when
#' `track = FALSE`) or across time points (when `track = TRUE`). Importantly,
#' there is no guarantee that the same ID corresponds to the same ecotone from
#' one time point to another, particularly when `track = FALSE`.
#'
#' * __buffer__: Logical: whether the ecotone has reached the (buffered) edge(s)
#' of the spatial domain at each time point.
#'
#' * __x0, ..., x1__: Columns with the prefix `x` give ecotone locations at
#' the corresponding fractions. `x0` and `x1` (locations of the left and right
#' edges, respectively) are always included. Additional columns will be
#' included for each value of `at`.
#'
#' * __w__: The width of ecotones, computed as the distance between locations
#' `x0` and `x1`.
#'
#' This data frame also has an attribute, `dx`, which stores the distance
#' between nodes in the spatial domain for convenience.
#'
#' `ecotone_dynamics()` returns a data frame of the same form as returned by
#' `ecotone_states()`, but columns for locations (`x0`, ..., `x1`) and width
#' (`w`) now represent their rates of change per unit time, computed from one
#' time point to the next within ecotone IDs.
#'
#' `ecotone_dynamics_asymptotic()` returns a numeric matrix of (approximately)
#' asymptotic values estimated for ecotone quantities (`x0`, ..., `x1`, `w`)
#' within ecotone IDs, where rows are IDs and columns are quantities. Rows and
#' columns are named. Matrix elements for which asymptotic values were not found
#' (or could not be estimated) are `NA`.
#'
#' @name ecotone_analysis
#'
#' @examples
#' # Two-species simulation
#' diam <- 50
#' nodes <- 2^10 + 1
#' sim <- sim_IDE(
#'   model = beverton_holt(2),
#'   kernel = normal(),
#'   diam = diam,
#'   nodes = nodes,
#'   init = list(
#'     N1 = c(1, rep(0, nodes - 1)),
#'     N2 = c(rep(0, nodes - 1), 1)
#'   )
#' )
#'
#' # Compute ecotone states
#' states <- ecotone_states(sim)
#'
#' # Compute dynamics of ecotone states
#' dynamics <- ecotone_dynamics(states)
#'
#' # Alternatively, compute (approximately) asymptotic dynamics
#' dynamics_asymptotic <- ecotone_dynamics_asymptotic(states)
NULL

#' @rdname ecotone_analysis
#' @export
ecotone_states <- function(x,
                           groups = NULL,
                           reduce = FALSE,
                           ymin = 0,
                           ymax = Inf,
                           at = 0.5,
                           buffer = 0,
                           track = TRUE,
                           messages = TRUE,
                           warnings = TRUE,
                           ...) {
  # x must be an object of class ecowave_sim
  checkmate::assert_class(x, classes = "ecowave_sim")

  # Extract info about population variables (referred to as state variables
  # elsewhere, renamed here to avoid confusion with ecotone states)
  popvars <- names(x$y)
  names(popvars) <- popvars

  # groups must be a list of character vectors
  # groups must also have exactly one or two unique elements
  groups <- groups %||% as.list(popvars)
  checkmate::assert_list(
    groups,
    types = "character",
    min.len = 1,
    max.len = 2,
    unique = TRUE
  )

  # groups must have unique names
  names(groups) <- names(groups) %||% paste0(".S", 1:length(groups))
  checkmate::assert_names(names(groups), type = "strict")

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
  checkmate::assert_names(names(ymin), permutation.of = sysvars)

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
  checkmate::assert_names(names(ymax), permutation.of = sysvars)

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
  checkmate::assert_numeric(at, any.missing = FALSE, unique = TRUE)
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
      x0 <- NA_real_
      x1 <- NA_real_
    }

    # Compute locations of edges and specified fractions
    xp <- sapply(at, \(p) x0 + p * (x1 - x0))
  },
  simplify = FALSE
  )

  # buffer must be a non-negative number no greater than the domain radius
  checkmate::assert_number(buffer, lower = 0, upper = x$args$diam / 2)

  # Identify edges of the domain with buffer
  edges <- range(x$x)
  edges[1] <- edges[1] + buffer
  edges[2] <- edges[2] - buffer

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

    # Count the number of ecotones
    n <- sum(!is.na(li$x0) & !is.na(li$x1))

    # Prepare ecotone IDs
    if (n == 0) {
      id <- NA_integer_
    } else {
      id <- 1:n
    }

    # Construct data frame of metadata
    df <- data.frame(t = as.integer(i - 1), n = n, id = id, edge = NA)

    # Bind locations to metadata
    df <- cbind(df, li)

    # Detect domain edges
    df$edge <- df$x0 <= edges[1] | df$x1 >= edges[2]

    # Compute ecotone width
    df$w <- df$x1 - df$x0

    df
  })

  # Combine data frames across time points
  out <- do.call(rbind, dfs)

  # Ensure results are sorted by t and id
  out <- out[order(out$t, out$id), ]

  # track must be logical of length 1
  checkmate::assert_logical(track, any.missing = FALSE, len = 1)

  # If specified, implement ecotone-tracking algorithm
  if (track) {
    out <- track_ecotones(out, ...)
  }

  # messages and warnings must be logicals of length 1
  checkmate::assert_logical(messages, any.missing = FALSE, len = 1)
  checkmate::assert_logical(warnings, any.missing = FALSE, len = 1)

  # Report the number of ecotones found
  nmax <- max(out$n)
  if (warnings && nmax == 0) {
    warning("No ecotones found", call. = FALSE)
  } else if (messages) {
    message("Found up to ", nmax, " ecotone(s) per time point")
  }

  # Store grid spacing (i.e., distance between nodes) as attribute
  attr(out, "dx") <- x$args$diam / (x$args$nodes - 1)

  row.names(out) <- NULL
  out
}

#' @rdname ecotone_analysis
#' @export
ecotone_dynamics <- function(x) {
  # x must be a data frame of numeric (including integer) columns
  # x must also have minimum dimensions as returned by ecotone_states()
  checkmate::assert_data_frame(
    x,
    types = c("numeric", "logical"),
    min.rows = 2,
    min.cols = 7,
    col.names = "strict"
  )

  # x must have columns for required metadata
  meta <- c("t", "n", "id", "edge")
  checkmate::assert_names(names(x), must.include = meta)

  # All other columns must be ecotone states with compliant names
  cols <- names(x)[!(names(x) %in% meta)]

  cols_var_name <- paste0(
    "names(x)[!(names(x) %in% c(",
    paste0("\"", meta, "\"", collapse = ", "),
    "))]"
  )

  checkmate::assert_character(
    cols,
    pattern = "^(x(0|1|0\\.[0-9]*[1-9])|w)$",
    .var.name = cols_var_name
  )

  # The following ecotone state columns are required
  checkmate::assert_names(
    cols,
    must.include = c("x0", "x1", "w"),
    .var.name = cols_var_name
  )

  # Identify unique ecotone IDs
  ids <- unique(x$id)

  # Loop through ids to compute ecotone dynamics
  dfs <- list()
  for (i in seq_along(ids)) {
    if (is.na(ids[i])) {
      # Get rows for which id is NA
      xi <- x[is.na(x$id), ]
    } else {
      # Get rows for focal id
      xi <- x[x$id == ids[i] & !is.na(x$id), ]
      if (nrow(xi) == 1) {
        # Dynamics cannot be computed for a single time point
        xi[, cols] <- NA_real_
      } else {
        # Ensure rows are ordered chronologically
        xi <- xi[order(xi$t), ]
        # Compute time steps
        dt <- diff(xi$t, 1)
        # Compute dynamics
        xi[-1, cols] <- apply(xi[, cols], 2, \(x) diff(x, 1) / dt)
        # Dynamics cannot be computed for the first time point
        xi[1, cols] <- NA_real_
      }
    }

    # Add focal rows to list
    dfs[[i]] <- xi
  }

  # Combine data frames across IDs
  out <- do.call(rbind, dfs)

  # Sort by t and id
  out <- out[order(out$t, out$id), ]

  row.names(out) <- NULL
  out
}

#' @rdname ecotone_analysis
#' @export
ecotone_dynamics_asymptotic <- function(x,
                                        n = 10,
                                        warmup = 0,
                                        dx = attr(x, "dx"),
                                        tol = .Machine$double.eps^0.5) {
  # Compute ecotone dynamics
  d <- ecotone_dynamics(x)

  # Stop if no ecotones were found
  if (max(d$n) == 0) {
    stop("No ecotones found", call. = FALSE)
  }

  # n must be a positive integer
  checkmate::assert_integerish(n, lower = 1, any.missing = FALSE, len = 1)

  # warmup must be a non-negative integer
  checkmate::assert_integerish(warmup, lower = 0, any.missing = FALSE, len = 1)

  # dx must be a non-negative number
  checkmate::assert_number(dx, lower = 0)

  # tol must be a non-negative number
  checkmate::assert_number(tol, lower = 0)

  # Get names of ecotone state variable columns
  meta <- c("t", "n", "id", "edge")
  cols <- names(d)[!(names(d) %in% meta)]
  names(cols) <- cols

  # Identify unique ecotone IDs
  ids <- sort(unique(d$id))
  names(ids) <- ids

  # Subset data to ecotones that are not at (buffered) edges
  # Detection of missings is included for both edge and id for redundancy
  d <- d[!d$edge & !is.na(d$edge) & !is.na(d$id), ]

  # Compute asymptotic dynamics, excluding warmup, for each id and variable
  out <- sapply(ids, \(i) {
    di <- d[d$id == i, ]
    di <- di[seq_len(nrow(di)) > warmup, ]
    sapply(cols, \(j) {
      # Try strict test first
      val <- asymp(di[[j]], n = n, dx = 0, tol = tol)
      # Fall back to more permissive test if needed
      if (is.na(val)) {
        dxj <- ifelse(j == "w", 2 * dx, dx)
        val <- asymp(di[[j]], n = n, dx = dxj, tol = tol)
      }
      val
    })
  })

  t(out)
}

#' Track ecotones (internal function)
#'
#' @param x A data frame as returned by [ecotone_states()].
#' @param tol A tolerance threshold for testing equality of distances.
#'
#' @returns `x`, sorted by columns `t` and `id`, with `id` potentially modified.
#' @keywords internal
#'
#' @seealso [ecotone_analysis]
track_ecotones <- function(x, tol = .Machine$double.eps^0.5) {
  # Minimal argument checks
  checkmate::assert_data_frame(x)
  checkmate::assert_number(tol, lower = 0)

  # Initialize output object
  out <- x

  # Ensure output object is sorted by t and id
  out <- out[order(out$t, out$id), ]

  # Get unique time points
  times <- sort(unique(out$t))

  # Initialize ecotone ID counter
  ids <- max(0L, out$id[out$t == times[1]], na.rm = TRUE)

  # Loop through time points to track ecotones
  for (i in seq_along(times)[-1]) {
    # Get indices for current and previous time points
    now <- which(out$t == times[i])
    last <- which(out$t == times[i - 1])

    # Get ecotone IDs
    ids_now <- out$id[now]
    ids_last <- out$id[last]

    # Check for existence of ecotones
    ecotone_now <- any(!is.na(ids_now))
    ecotone_last <- any(!is.na(ids_last))

    # Branch based on existence of ecotones
    if (ecotone_now && ecotone_last) {
      # Compute distances between current and previous edges
      dx0 <- sapply(out$x0[now], \(x) abs(x - out$x0[last]))
      dx1 <- sapply(out$x1[now], \(x) abs(x - out$x1[last]))

      # Compute total distances between current and previous edges
      dx <- matrix(dx0 + dx1, nrow = length(last), ncol = length(now))

      # Identify parents (i.e., nearest past ecotones)
      nearest <- apply(dx, 2, which.min)
      new_ids <- ids_last[nearest]

      # Resolve duplicated parents based on distance from parent
      dmin <- apply(dx, 2, min)
      dups <- unique(nearest[duplicated(nearest)])
      for (j in dups) {
        # Get indices with duplicated parents
        candidates <- which(nearest == j)

        # Identify target based on minimum distance from parent
        is_target <- abs(dmin[candidates] - min(dmin[candidates])) <= tol
        target <- candidates[is_target]

        # Clear indices for failed candidates
        failed <- candidates[!is_target]
        new_ids[failed] <- 0L

        # Clear indices for unresolved targets
        if (length(target) > 1) {
          new_ids[target] <- 0L
        }
      }

      # Clear indices for tied parents (masked by which.min) as unresolved
      tied <- apply(dx, 2, \(x) sum(abs(x - min(x)) <= tol) > 1)
      new_ids[tied] <- 0L

      # Create new ecotone IDs as needed
      if (any(new_ids == 0)) {
        new_ids[new_ids == 0] <- seq_len(sum(new_ids == 0)) + ids
      }

      # Assign ecotone IDs
      out$id[now] <- new_ids
      ids <- max(ids, new_ids, na.rm = TRUE)
    } else if (ecotone_now && !ecotone_last) {
      # Create and assign new ecotone IDs
      new_ids <- seq_along(ids_now) + ids
      out$id[now] <- new_ids
      ids <- max(ids, new_ids, na.rm = TRUE)
    } else {
      # Do nothing
    }
  }

  # Sort output object by t and id again
  out <- out[order(out$t, out$id), ]

  out
}

#' Estimate the (approximately) asymptotic value of a vector
#'
#' @param x A numeric vector.
#' @inheritParams ecotone_analysis
#'
#' @returns
#' If an asymptotic value is found, a numeric vector of length 1 that is the
#' estimated (mean) asymptotic value of `x`. If not, `NA`.
#'
#' @noRd
asymp <- function(x, n, dx, tol) {
  # Minimal argument checks
  checkmate::assert_numeric(x)
  checkmate::assert_integerish(n, lower = 1, any.missing = FALSE, len = 1)
  checkmate::assert_number(dx, lower = 0)
  checkmate::assert_number(tol, lower = 0)

  # Get the number of elements in x
  len <- length(x)

  # Loop through elements to find the start of asymptotic values
  i <- 1
  is_asymptotic <- FALSE
  while ((i + n) <= len && !is_asymptotic) {
    if (!is.na(x[i])) {
      # Test approximate equality with all later elements
      # Keeping alternative (less strict) test as a comment for reference
      # is_asymptotic <- all(abs(x[i] - x[(i + 1):len]) <= (dx + tol))
      is_asymptotic <- (max(x[i:len]) - min(x[i:len])) <= (dx + tol)
      is_asymptotic <- ifelse(is.na(is_asymptotic), FALSE, is_asymptotic)
    }
    i <- i + 1
  }

  # Return NA if asymptotic values were not found
  if (!is_asymptotic) {
    return(NA_real_)
  }

  # Get asymptotic values of x
  x_asymp <- x[(i - 1):len]

  # Return mean of asymptotic values
  # na.rm = TRUE is not needed here because segments containing NAs cannot be
  # reliably tested for asymptotic values
  mean(x_asymp)
}
