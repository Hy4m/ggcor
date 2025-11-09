#' Bezier Line Layer
#' @description Similar to `geom_curve()`, only the `curvature` of each
#' curve can be set separately, and the start and end nodes of each curve
#' are drawn at the same time.
#'
#' @param drop logical. If TRUE, will remove duplicated nodes.
#' @param node.shape,node.colour,node.fill,node.size aesthetics of nodes. If set
#' to one-length vector, means that start and end points are the same. If set to
#' two-length vector, means that the first element set to start points, and the
#' last set to end points.
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_curve
#' @section Aesthetics:
#' `geom_bezier()` understands the following aesthetics (required aesthetics are in bold):
#'
#'   - **`x`**
#'   - **`y`**
#'   - **`xend`**
#'   - **`yend`**
#'   - `colour`
#'   - `fill`
#'   - `linewidth`
#'   - `linetype`
#'   - `alpha`
#'   - `shape`
#'   - `size`
#'   - `stroke`
#' @importFrom grid gTree gList curveGrob gpar
#' @rdname geom_bezier
#' @keywords internal
#' @author Hou Yun
#' @export
geom_bezier <- function(mapping = NULL,
                        data = NULL,
                        stat = "identity",
                        position = "identity",
                        ...,
                        orientation = NA,
                        breaks = c(0.4, 0.6),
                        heights = c(0, 1),
                        drop = TRUE,
                        node.shape = 21,
                        node.colour = "blue",
                        node.fill = "red",
                        node.size = 2,
                        arrow = NULL,
                        arrow.fill = NULL,
                        lineend = "butt",
                        na.rm = FALSE,
                        show.legend = NA,
                        inherit.aes = TRUE) {
  check_bool(drop)
  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomBezier,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list2(
      orientation = orientation,
      breaks = breaks,
      heights = heights,
      drop = drop,
      node.shape = node.shape,
      node.colour = node.colour,
      node.fill = node.fill,
      node.size = node.size,
      arrow = arrow,
      arrow.fill = arrow.fill,
      lineend = lineend,
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname ggcor-extensions
#' @format NULL
#' @usage NULL
GeomBezier <- ggproto(
  "GeomBezier", Geom,
  default_aes = aes(
    colour = from_theme(colour %||% ink),
    fill = from_theme(fill %||% NA),
    alpha = NA,
    linewidth = from_theme(linewidth),
    linetype = from_theme(linetype),
    shape = from_theme(pointshape),
    size = from_theme(pointsize %||% 2),
    stroke = from_theme(borderwidth)
  ),
  required_aes = c("x", "y", "xend", "yend"),
  draw_panel = function(self, data, panel_params, coord,
                        orientation = NA,
                        breaks = c(0.4, 0.6),
                        heights = c(0, 1),
                        drop = TRUE,
                        node.shape = NULL,
                        node.colour = NULL,
                        node.fill = NULL,
                        node.size = NULL,
                        ncp = 5,
                        arrow = NULL,
                        arrow.fill = NULL,
                        lineend = "butt",
                        na.rm = FALSE) {
    ## only works for linear coordinate
    if (!coord$is_linear()) {
      cli_abort("`geom_bezier()` is not implemented for non-linear coordinates.")
    }

    ## if empty data, return zeroGrob
    if (empty(data)) {
      return(zeroGrob())
    }

    ## aesthetic
    position <- data[c("x", "y", "xend", "yend", "group")]
    aesthetic <- data[setdiff(names(data), names(position))]
    ## need extract node points data firstly, because we need use non-transform
    ## data passing on to GeomPoint$draw_panel()
    points <- vec_interleave(
      data[setdiff(names(data), c("xend", "yend"))],
      rename(data[setdiff(names(data), c("x", "y"))],
        "x" = "xend",
        "y" = "yend"
      )
    )
    points$ind <- rep(1:2, nrow(data))

    ## start and end points should be detected separately?
    if (drop) {
      points <- points[vec_unique_loc(points[c("x", "y")]), , drop = FALSE]
    }

    extra <- data_frame0(
      colour = node.colour,
      fill = node.fill,
      size = node.size,
      shape = node.shape,
      .size = 2
    )
    if (!empty(extra)) {
      extra <- extra[points$ind, , drop = FALSE]
      points <- vec_cbind(points[setdiff(names(points), names(extra))], extra)
    }

    ## aesthetic
    data <- coord$transform(data, panel_params)
    data$group <- seq_len(nrow(data))

    aesthetic <- data[setdiff(names(data), c("x", "y", "xend", "yend", "group"))]
    arrow.fill <- arrow.fill %||% data$colour
    data <- purrr::map_dfr(split(data, data$group), function(row) {
      inject(control_points(!!!row,
        breaks = breaks, heights = heights,
        orientation = orientation
      ))
    })
    data <- data[order(data$group), , drop = FALSE]
    ## draw curve
    curves <- grid::bezierGrob(
      x = data$x,
      y = data$y,
      id = data$group,
      default.units = "native",
      arrow = arrow,
      gp = gg_par(
        col = alpha(aesthetic$colour, aesthetic$alpha),
        fill = fill_alpha(arrow.fill, aesthetic$alpha),
        lwd = aesthetic$linewidth * .pt,
        lty = aesthetic$linetype,
        lineend = lineend
      )
    )

    gTree(
      children = gList(
        curves,
        GeomPoint$draw_panel(points, panel_params, coord, na.rm = na.rm)
      ),
      name = "geom_Bezier"
    )
  },
  draw_key = draw_key_path,
  rename_size = TRUE
)

#' @noRd
control_points <- function(x = 0,
                           y = 0,
                           xend = 1,
                           yend = 1,
                           breaks = c(0.4, 0.6),
                           heights = c(0, 1),
                           orientation = NULL,
                           ...) {
  if (x == xend && y == yend) {
    return(data_frame0(
      x = vec_recycle(x, size = 4),
      y = vec_recycle(y, size = 4)
    ))
  }
  if (is.null(orientation) || is.na(orientation)) {
    orientation <- if (x == xend) "y" else "x"
  }
  orientation <- arg_match0(orientation, c("x", "y"))
  size <- vec_size_common(breaks, heights)
  breaks <- vec_recycle(breaks, size)
  heights <- vec_recycle(heights, size)
  if (orientation == "x") {
    x <- c(x, x + (xend - x) * breaks, xend)
    y <- c(y, y + (yend - y) * heights, yend)
  } else {
    x <- c(x, x + (xend - x) * heights, xend)
    y <- c(y, y + (yend - y) * breaks, yend)
  }

  data_frame0(x = x, y = y, ...)
}
