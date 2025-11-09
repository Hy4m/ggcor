#' @title Circular Layout
#' @description arranges nodes in circles according to group information.
#' @param g igraph object.
#' @param layout function used to calculate node positions.
#' @param center a list named with x and y.
#' @param group if NULL (default), all nodes will be treated as single group.
#' @param zoom numeric, ranges from 0 to 1.
#' @param ... other parameters passing to `layout` function.
#' @return a two-columns matrix.
#' @family layout
#' @rdname layout_circle
#' @author Hou Yun
#' @export
layout_within_circle <- function(g,
                                 layout = NULL,
                                 group = NULL,
                                 center = NULL,
                                 zoom = TRUE,
                                 ...) {
  if (empty_graph(g)) {
    return(matrix(nrow = 0, ncol = 2))
  }

  group <- enquo(group)
  if (quo_is_null(group)) {
    group <- vec_recycle(1L, igraph::vcount(g))
  } else {
    nodes <- igraph::as_data_frame(g, "vertices")
    group <- eval_tidy(group, nodes)
    group <- vec_recycle(group, nrow(nodes))
  }

  layout <- layout %||% igraph::layout.auto
  gen_in_circle(
    g = g,
    layout = layout,
    group = as.character(group),
    center = center,
    zoom = zoom,
    ...
  )
}

#' @rdname layout_circle
#' @family layout
#' @export
layout_on_circle <- function(g,
                             group = NULL,
                             center = NULL,
                             zoom = TRUE) {
  if (empty_graph(g)) {
    return(matrix(nrow = 0, ncol = 2))
  }

  group <- enquo(group)
  if (quo_is_null(group)) {
    group <- vec_recycle(1L, igraph::vcount(g))
  } else {
    nodes <- igraph::as_data_frame(g, "vertices")
    group <- eval_tidy(group, nodes)
    group <- vec_recycle(group, nrow(nodes))
  }

  gen_circle(
    nodes = igraph::vertex_attr(g, "name"),
    group = as.character(group),
    center = center,
    zoom = zoom
  )
}

#' @rdname layout_circle
#' @family layout
#' @export
layout_zoomin_circle <- function(g,
                                 layout = NULL,
                                 center = NULL,
                                 ...) {
  check_function(layout, allow_null = TRUE)
  layout <- layout %||% igraph::layout.auto
  xy <- layout(g, ...)
  if (nrow(xy) < 1) {
    return(matrix(ncol = 2, nrow = 0))
  }

  x <- xy[, 1, drop = TRUE]
  y <- xy[, 2, drop = TRUE]
  if (is.null(center)) {
    cx <- mean(x, na.rm = TRUE)
    cy <- mean(y, na.rm = TRUE)
  } else {
    cx <- center$x %||% mean(x, na.rm = TRUE)
    cy <- center$y %||% mean(y, na.rm = TRUE)
  }

  zoomin_circle(xy, cx, cy, 1)
}

#' @title Packcircle Layout
#' @description arranges nodes by degree.
#' @param g igraph object.
#' @param degree if NULL (default), will use \code{igraph::degree()} to
#' calculate degree.
#' @param ... other parameters passing to
#' \code{packcircles::circleProgressiveLayout()} function.
#' @return a two-columns matrix.
#' @family layout
#' @rdname layout_packcircles
#' @author Hou Yun
#' @export
layout_packcircles <- function(g, degree = NULL, ...) {
  check_installed("packcircles", reason = "for `layout_packcircles()`")
  if (empty_graph(g)) {
    return(matrix(nrow = 0, ncol = 2))
  }

  degree <- enquo(degree)
  if (quo_is_null(degree)) {
    degree <- igraph::degree(g)
  } else {
    nodes <- igraph::as_data_frame(g, "vertices")
    degree <- eval_tidy(degree, nodes)
    degree <- vec_recycle(degree, nrow(nodes))
  }
  xy <- packcircles::circleProgressiveLayout(x = degree, ...)
  as.matrix(xy[1:2])
}

#' @noRd
gen_circle <- function(nodes, group, center, zoom = 0.618) {
  group <- split(nodes, group)
  ll <- length(group)
  nm <- names(group)
  n <- vapply(group, length, numeric(1))

  if (is.null(center)) {
    if (ll == 1L) {
      cx <- setNames(0, nm)
      cy <- setNames(0, nm)
    } else {
      tt <- seq(0, 2 * pi, length.out = ll + 1L)[-(ll + 1L)]
      cx <- setNames(cos(tt), nm)
      cy <- setNames(sin(tt), nm)
    }
  } else {
    cx <- get_center(center$x, nm)
    cy <- get_center(center$y, nm)
  }

  if (ll == 1L) {
    if (n == 1) {
      xy <- matrix(c(cx, cy), ncol = 2, byrow = FALSE)
    } else {
      t <- seq(0, 2 * pi, length.out = n + 1L)[-(n + 1L)]
      xy <- matrix(c(cos(t) + cx, sin(t) + cy), ncol = 2, byrow = FALSE)
    }
  } else {
    r <- min(
      vapply(nm, function(.nm) {
        other <- setdiff(nm, .nm)
        min(euclidean_dist(cx[other], cy[other], cx[.nm], cy[.nm]), na.rm = TRUE) / 2
      }, numeric(1)),
      na.rm = TRUE
    )

    if (zoom) {
      r <- setNames(sqrt(0.618) * r * sqrt(n / max(n)), nm)
    } else {
      r <- setNames(vec_recycle(sqrt(0.618) * r, ll), nm)
    }

    ids <- unlist(unname(lapply(group, function(g) ids(g, nodes))))
    xy <- matrix(nrow = 0, ncol = 2)
    for (ii in nm) {
      if (n[ii] == 1) {
        xy <- rbind(xy, matrix(c(cx[ii], cy[ii]),
          ncol = 2,
          byrow = FALSE
        ))
      } else {
        t <- seq(0, 2 * pi, length.out = n[ii] + 1L)[-(n[ii] + 1L)]
        xy <- rbind(xy, matrix(c(r[ii] * cos(t) + cx[ii], r[ii] * sin(t) + cy[ii]),
          ncol = 2,
          byrow = FALSE
        ))
      }
    }
    xy <- reorder_by_ids(xy, ids)
  }
  xy
}

#' @noRd
gen_in_circle <- function(g,
                          layout,
                          group,
                          center,
                          zoom = TRUE,
                          ...) {
  nodes <- igraph::vertex_attr(g, "name")
  group <- split(nodes, group)
  n <- vapply(group, length, numeric(1))
  ll <- length(group)
  nm <- names(group)

  if (is.null(center)) {
    if (ll == 1L) {
      cx <- setNames(0, nm)
      cy <- setNames(0, nm)
    } else {
      tt <- seq(0, 2 * pi, length.out = ll + 1L)[-(ll + 1L)]
      cx <- setNames(cos(tt), nm)
      cy <- setNames(sin(tt), nm)
    }
  } else {
    cx <- get_center(center$x, nm)
    cy <- get_center(center$y, nm)
  }

  coords <- structure(as.list(vec_recycle(NA, ll)), names = nm)
  for (ii in nm) {
    subg <- igraph::subgraph(g, which(nodes %in% group[[ii]]))
    coords[[ii]] <- layout(subg, ...)
  }

  if (ll == 1L) {
    xy <- zoomin_circle(coords[[nm]], cx, cy, 1)
  } else {
    r <- min(
      vapply(nm, function(.nm) {
        other <- setdiff(nm, .nm)
        min(euclidean_dist(cx[other], cy[other], cx[.nm], cy[.nm]), na.rm = TRUE) / 2
      }, numeric(1)),
      na.rm = TRUE
    )

    if (zoom) {
      r <- setNames(sqrt(abs(0.618)) * r * sqrt(n / max(n)), nm)
    } else {
      r <- setNames(vec_recycle(sqrt(abs(0.618)) * r, ll), nm)
    }

    ids <- unlist(lapply(group, function(g) ids(g, nodes)))
    xy <- matrix(nrow = 0, ncol = 2)
    for (ii in nm) {
      xy <- rbind(xy, zoomin_circle(coords[[ii]], cx[ii], cy[ii], r[ii]))
    }
    xy <- reorder_by_ids(xy, ids)
  }
  xy
}

#' @noRd
euclidean_dist <- function(x, y, cx, cy) {
  sqrt((x - cx)^2 + (y - cy)^2)
}

#' @noRd
get_center <- function(x,
                       name,
                       error_arg = "",
                       call = caller_env()) {
  nm <- names(x)
  if (is.null(nm)) {
    out <- setNames(vec_recycle(x, length(name)), name)
  } else {
    inner <- intersect(nm, name)
    other <- nm[nm == ""]
    if ((length(inner) + length(other)) < length(name)) {
      cli_abort("{.field {error_arg}} of `center` parameter is so short.",
        call = call
      )
    }
    out <- setNames(vec_init(numeric(), length(name)), name)
    out[name %in% nm] <- x[name[name %in% nm]]
    out[!name %in% nm] <- x[nm == ""][seq_len(length(name) - length(inner))]
  }
  out
}

#' @noRd
zoomin_circle <- function(mat, cx, cy, r) {
  x <- mat[, 1, drop = TRUE]
  y <- mat[, 2, drop = TRUE]
  cx0 <- mean(x, na.rm = TRUE)
  cy0 <- mean(y, na.rm = TRUE)
  x <- x - cx0
  y <- y - cy0

  d <- euclidean_dist(x, y, 0, 0)
  z <- r / max(d, na.rm = TRUE)
  x <- x * z + cx
  y <- y * z + cy
  matrix(c(x, y), ncol = 2, byrow = FALSE)
}

#' @noRd
ids <- function(x, y) {
  vapply(x, function(.x) {
    which(.x == y)
  }, numeric(1), USE.NAMES = FALSE)
}

#' @noRd
reorder_by_ids <- function(mat, ids) {
  ids <- setNames(ids, seq_along(ids))
  ids <- as.integer(names(sort(ids)))
  mat[ids, , drop = FALSE]
}
