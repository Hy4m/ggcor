#' Curve Layer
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
#' `geom_curve2()` understands the following aesthetics (required aesthetics are in bold):
#'
#'   - **`x`**
#'   - **`y`**
#'   - **`xend`**
#'   - **`yend`**
#'   - `colour`
#'   - `linewidth`
#'   - `linetype`
#'   - `alpha`
#'   - `curvature`
#' @importFrom grid gTree gList curveGrob gpar
#' @rdname geom_curve2
#' @keywords internal
#' @author Hou Yun
#' @export
geom_curve2 <- function(mapping = NULL,
                        data = NULL,
                        stat = "identity",
                        position = "identity",
                        ...,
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
    geom = GeomCurve2,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list2(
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
GeomCurve2 <- ggproto(
  "GeomCurve2", GeomCurve,
  default_aes = aes(
    colour = from_theme(colour %||% ink),
    fill = from_theme(fill %||% NA),
    linewidth = from_theme(linewidth),
    linetype = from_theme(linetype),
    alpha = NA,
    curvature = 0,
    angle = 90,
    shape = from_theme(pointshape),
    size = from_theme(pointsize %||% 2),
    stroke = from_theme(borderwidth)
  ),
  required_aes = c("x", "y", "xend", "yend"),
  draw_panel = function(self, data, panel_params, coord,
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
      cli_abort("`geom_curve2()` is not implemented for non-linear coordinates.")
    }

    ## if empty data, return zeroGrob
    if (empty(data)) {
      return(zeroGrob())
    }

    ## need extract node points data firstly, because we need use non-transform
    ## data passing on to GeomPoint$draw_panel()
    start <- data[setdiff(names(data), c("xend", "yend"))]
    end <- rename(data[setdiff(names(data), c("x", "y"))], "x" = "xend", "y" = "yend")
    points <- vec_interleave(start, end)
    points$idx <- rep(1:2, nrow(data))

    ## start and end points should be detected separately?
    if (drop) {
      keep <- vec_unique_loc(points[c("x", "y")])
      points <- points[keep, , drop = FALSE]
    }

    extra <- data_frame0(
      colour = node.colour,
      fill = node.fill,
      size = node.size,
      shape = node.shape,
      .size = 2
    )
    if (!empty(extra)) {
      extra <- extra[points$idx, , drop = FALSE]
      points <- vec_cbind(points[setdiff(names(points), names(extra))], extra)
    }

    ## 1. transform data
    ## 2. if arrow.fill is null, use colour of curve instead
    data <- coord$transform(data, panel_params)
    arrow.fill <- arrow.fill %||% data$colour
    ## draw curve
    curves <- lapply(split(data, seq_len(nrow(data))), function(row) {
      curveGrob(
        x1 = row$x,
        y1 = row$y,
        x2 = row$xend,
        y2 = row$yend,
        default.units = "native",
        arrow = arrow,
        curvature = row$curvature,
        angle = row$angle,
        ncp = ncp,
        square = FALSE,
        squareShape = 1,
        inflect = FALSE,
        open = TRUE,
        gp = gpar(
          col = alpha(row$colour, row$alpha),
          fill = fill_alpha(arrow.fill, row$alpha),
          lwd = row$linewidth * .pt,
          lty = row$linetype,
          lineend = lineend
        )
      )
    })

    gTree(
      children = inject(gList(
        !!!curves,
        GeomPoint$draw_panel(points, panel_params, coord, na.rm = na.rm)
      )),
      name = "geom_curve2"
    )
  },
  draw_key = draw_key_path,
  rename_size = TRUE
)
