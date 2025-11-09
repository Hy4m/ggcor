#' Square Layer
#'
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_rect
#' @section Aesthetics:
#' \code{geom_square()} understands the following aesthetics (required aesthetics are in bold):
#'     \itemize{
#'       \item \strong{\code{x}}
#'       \item \strong{\code{y}}
#'       \item \code{r0}
#'       \item \code{alpha}
#'       \item \code{colour}
#'       \item \code{fill}
#'       \item \code{linetype}
#'       \item \code{linewidth}
#'    }

#' @rdname geom_square
#' @export
geom_square <- function(mapping = NULL,
                        data = NULL,
                        stat = "identity",
                        position = "identity",
                        ...,
                        na.rm = FALSE,
                        show.legend = NA,
                        inherit.aes = TRUE) {
  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomSquare,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list2(
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname ggcor-extensions
#' @format NULL
#' @usage NULL
#' @export
GeomSquare <- ggproto(
  "GeomSquare", Geom,
  default_aes = aes(
    r0 = 0.5,
    colour = from_theme(colour %||% NA),
    fill = from_theme(fill %||% col_mix(ink, paper, 0.35)),
    linewidth = from_theme(borderwidth),
    linetype = from_theme(bordertype),
    alpha = NA
  ),
  required_aes = c("x", "y"),
  draw_panel = function(self, data, panel_params, coord, linejoin = "mitre",
                        lineend = "butt") {
    aesthetics <- setdiff(names(data), c("x", "y", "r0"))
    dd <- point_to_square(data$x, data$y, data$r0)
    data <- cbind(dd, data[, aesthetics, drop = FALSE])
    GeomRect$draw_panel(data, panel_params, coord,
      linejoin = linejoin,
      lineend = lineend
    )
  },
  rename_size = TRUE,
  draw_key = draw_key_polygon
)

#' @noRd
point_to_square <- function(x, y, r0) {
  r0 <- 0.5 * sign(r0) * sqrt(abs(r0))
  data_frame0(
    xmin = -r0 + x,
    xmax = r0 + x,
    ymin = -r0 + y,
    ymax = r0 + y
  )
}
