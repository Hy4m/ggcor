#' @title Set Default Color Pallete
#' @description Set default color pallete for \code{\link{qcorrplot}}.

#' @param is.corr logical. If `TRUE` means draw a correlation graph.
#' @param colours vector of colours to use for n-colour gradient.
#' @param breaks a numeric vector of positions.
#' @param labels a character vector giving labels (must be same length as breaks).
#' @param limits a numeric vector of length two providing limits of the scale.
#' @param scale.fun scale function (e.g `ggplot2::scale_fill_gradientn`), or character
#' name (e.g "scale_fill_gradientn"), or it's short name (e.g "fill_gradientn").
#' @param is_corr,scale_fun `r lifecycle::badge("deprecated")`
#' @param ... other parameters passing to \code{scale_fill_gradientn}.
#' @rdname set_style
#' @author Hou Yun
#' @export
#' @examples
#' ## use corrplot style
#' set_corrplot_style()
#' corr <- correlate(mtcars) |> as_md_tbl()
#' qcorrplot(corr) + geom_square()
#' ## use custom colour palette
#' set_corrplot_style(colours = c("red", "white", "blue"))
#' qcorrplot(corr) + geom_square()
#' ## use custom scale
#' set_corrplot_style(scale.fun = ggplot2::scale_fill_viridis_c)
#' qcorrplot(corr) + geom_square()
#' ## reset to default scale
#' set_default_style()
#' qcorrplot(corr) + geom_square()
set_corrplot_style <- function(is.corr = TRUE,
                               colours = NULL,
                               breaks = NULL,
                               labels = NULL,
                               limits = NULL,
                               scale.fun = "fill_gradientn",
                               is_corr = deprecated(),
                               scale_fun = deprecated(),
                               ...) {
  if (lifecycle::is_present(is_corr)) {
    deprecate_warn(
      "1.0.0", "ggcor::set_corrplot_style(is_corr = )",
      "ggcor::set_corrplot_style(grid.corr = )"
    )
    is.corr <- is_corr
  }
  if (lifecycle::is_present(scale_fun)) {
    deprecate_warn(
      "1.0.0", "ggcor::set_corrplot_style(scale_fun = )",
      "ggcor::set_corrplot_style(scale.fun = )"
    )
    scale.fun <- scale_fun
  }

  if (!is.function(scale.fun)) {
    if (!grepl("^scale_", scale.fun, fixed = TRUE)) {
      scale.fun <- paste0("scale_", scale.fun)
    }

    scale.fun <- switch(scale.fun,
      "scale_fill_gradientn" = scale_fill_gradientn,
      match.fun(scale.fun)
    )
  }


  allow_args <- names(formals(scale.fun))
  colours <- if (isTRUE(is.corr)) colours %||% red_blue else purple_blue
  if (isTRUE(is.corr)) {
    labels <- labels %||% breaks
    breaks <- breaks %||% seq(-1, 1, length.out = 5)
    labels <- labels %||% breaks
    limits <- limits %||% c(-1, 1)
  } else {
    breaks <- breaks %||% waiver()
    labels <- labels %||% waiver()
    limits <- limits %||% NULL
  }

  if ("colours" %in% allow_args) {
    style <- scale.fun(
      colours = colours,
      breaks = breaks,
      labels = labels,
      limits = limits,
      ...
    )
  } else {
    style <- scale.fun(
      breaks = breaks,
      labels = labels,
      limits = limits,
      ...
    )
  }
  options(ggcor.corrplot.style = style)

  invisible()
}

#' @rdname set_style
#' @export
set_default_style <- function() {
  options(ggcor.corrplot.style = NULL)

  invisible()
}

#' @noRd
red_blue <- c(
  "#67001F", "#B2182B", "#D6604D", "#F4A582", "#FDDBC7", "#F7F7F7",
  "#D1E5F0", "#92C5DE", "#4393C3", "#2166AC", "#053061"
)

#' @noRd
purple_blue <- c(
  "#FFF7FB", "#ECE7F2", "#D0D1E6", "#A6BDDB", "#74A9CF", "#3690C0",
  "#0570B0", "#045A8D", "#023858"
)

#' @noRd
set2 <- c(
  "#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3", "#A6D854", "#FFD92F",
  "#E5C494", "#B3B3B3"
)
