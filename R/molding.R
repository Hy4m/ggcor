#' Molding Layer
#' @description This function can be regarded as an extension of geom_point,
#' allowing users to set a variety of marker styles via the mold parameter.
#'
#' @param mold any object can coercing to `grob` object.
#' @param moldsize.units units of molding size.
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_polygon
#' @section Aesthetics:
#' `geom_molding()` understands the following aesthetics (required aesthetics are in bold):
#'
#'   - **`x`**
#'   - **`y`**
#'   - `moldsize`
#'   - `colour`
#'   - `fill`
#'   - `linewidth`
#'   - `linetype`
#'   - `alpha`
#' @rdname geom_molding
#' @author Hou Yun
#' @export
geom_molding <- function(mapping = NULL,
                         data = NULL,
                         stat = "identity",
                         position = "identity",
                         ...,
                         mold = NULL,
                         moldsize.units = "cm",
                         lineend = "butt",
                         linejoin = "round",
                         linemitre = 10,
                         na.rm = FALSE,
                         show.legend = NA,
                         inherit.aes = TRUE) {
  mold <- mold %||% grid::circleGrob()
  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomMolding,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list2(
      mold = mold,
      moldsize.units = moldsize.units,
      lineend = lineend,
      linejoin = linejoin,
      linemitre = linemitre,
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname ggcor-extensions
#' @format NULL
#' @usage NULL
GeomMolding <- ggproto(
  "GeomMolding", Geom,
  default_aes = aes(
    moldsize = 1,
    colour = from_theme(colour %||% NA),
    fill = from_theme(fill %||% scales::col_mix(ink, paper, 0.2)),
    linewidth = from_theme(borderwidth),
    linetype = from_theme(bordertype),
    hjust = 0.5,
    vjust = 0.5,
    alpha = NA,
    angle = 0
  ),
  required_aes = c("x", "y"),
  draw_panel = function(self, data, panel_params, coord, mold = "circle",
                        moldsize.units = "cm", lineend = "butt",
                        linejoin = "round", linemitre = 10,
                        na.rm = FALSE) {
    if (empty(data)) {
      return(zeroGrob())
    }

    data <- coord$transform(data, panel_params)
    width <- height <- data$moldsize
    if (moldsize.units == "native") {
      width <- width / diff(panel_params$x.range)
      height <- height / diff(panel_params$y.range)
    }
    moldingGrob(
      mold = mold,
      x = data$x,
      y = data$y,
      width = width,
      height = height,
      hjust = data$hjust,
      vjust = data$vjust,
      angle = data$angle,
      moldsize.units = moldsize.units,
      default.units = "native",
      gp = gg_par(
        col = alpha(data$colour, data$alpha),
        fill = fill_alpha(data$fill, data$alpha),
        lwd = data$linewidth * .pt,
        lty = data$linetype,
        lineend = lineend,
        linejoin = linejoin,
        linemitre = linemitre
      )
    )
  },
  draw_key = draw_key_polygon,
  rename_size = TRUE
)

#' @noRd
moldingGrob <- function(mold,
                        x = 0.5,
                        y = 0.5,
                        width = 1,
                        height = width,
                        hjust = 0.5,
                        vjust = 0.5,
                        angle = 0,
                        moldsize.units = "cm",
                        default.units = "npc",
                        gp = gpar(),
                        name = NULL) {
  if (is.character(hjust)) {
    hjust <- arg_match0(hjust, c("left", "right", "centre"))
    hjust <- switch(hjust,
      "left" = 0,
      "right" = 1,
      "center" = 0.5
    )
  }
  if (is.character(vjust)) {
    vjust <- arg_match0(vjust, c("bottom", "top", "centre"))
    vjust <- switch(vjust,
      "bottom" = 0,
      "top" = 1,
      "center" = 0.5
    )
  }

  attrs <- data_frame0(
    x = x,
    y = y,
    width = width,
    height = height,
    hjust = hjust,
    vjust = vjust,
    angle = angle,
    !!!unclass(gp)
  )

  attrs$mold <- valid_mold(mold, size = nrow(attrs))
  gname <- setdiff(names(attrs), c("x", "y", "width", "height", "angle"))
  mold <- lapply(
    split(attrs, seq_len(nrow(attrs))),
    function(row) {
      temp <- inject(edit_gpar(grob = unname_grob(row$mold[[1]]), !!!row[gname]))
      edit_viewport(
        grob = temp,
        x = grid::unit(row$x, default.units),
        y = grid::unit(row$y, default.units),
        width = grid::unit(row$width, moldsize.units),
        height = grid::unit(row$height, moldsize.units),
        just = grid::valid.just(c(row$hjust, row$vjust)),
        angle = row$angle
      )
    }
  )
  class(mold) <- "gList"
  grid::gTree(children = mold, cl = "MoldingGrob")
}

#' @noRd
edit_gpar <- function(grob, ...) {
  if (inherits(grob, "gList")) {
    grob <- lapply(grob, function(g) edit_gpar(grob = g, ...))
    class(grob) <- "gList"
  } else {
    gp <- unclass(grob$gp)
    new <- list2(...)
    gp <- vec_c(gp, new[setdiff(names(new), names(gp))])
    class(gp) <- "gpar"
    grob <- grid::editGrob(grob = grob, gp = gp)
    if (inherits(grob, "gTree")) {
      grob$children <- do.call(
        grid::gList,
        lapply(
          grob$children,
          function(g) edit_gpar(g, ...)
        )
      )
    }
  }

  grob
}

#' @noRd
edit_viewport <- function(grob, ...) {
  if (inherits(grob, "gList")) {
    grob <- lapply(grob, function(g) edit_viewport(g, ...))
    class(grob) <- "gList"
  } else if (inherits(grob, "gTree")) {
    grob$vp <- grid::editViewport(vp = grob$vp %||% grid::viewport(), ...)
    ## grob$children <- do.call(grid::gList, lapply(grob$children, function(g) edit_viewport(g, ...)))
  } else {
    grob$vp <- grid::editViewport(vp = grob$vp %||% grid::viewport(), ...)
  }

  grob
}

#' @noRd
unname_grob <- function(grob) {
  if (inherits(grob, "gList")) {
    grob <- lapply(grob, unname_grob)
    class(grob) <- "gList"
  } else if (inherits(grob, "gTree")) {
    grob$name <- grob$name %||% ""
    grob <- grid::editGrob(grob = grob, name = NULL)
    grob$children <- do.call(grid::gList, lapply(grob$children, unname_grob))

    nm <- vapply(grob$children, function(g) g$name,
      character(1),
      USE.NAMES = FALSE
    )
    names(grob$children) <- nm
    grob$childrenOrder <- nm
  } else {
    grob$name <- grob$name %||% ""
    grob <- grid::editGrob(grob = grob, name = NULL)
  }
  grob
}

#' @noRd
valid_mold <- function(mold, size = NULL) {
  if (!is_bare_list(mold)) {
    mold <- list(mold)
  }

  valid <- vapply(mold, function(x) inherits(x, "grob") || inherits(x, "gList"),
    logical(1),
    USE.NAMES = FALSE
  )
  if (!all(valid)) {
    cli_abort("{.arg mold} must be a `grob` object or a `list` of it")
  }
  if (!is.null(size)) {
    if (length(mold) != 1L || length(mold) == size) {
      cli_abort(c("{.arg mold} must be length 1 or length {size}",
        i = "not length {length(mold)}"
      ))
    }
    mold <- vec_recycle(mold, size = size)
  }

  mold
}
