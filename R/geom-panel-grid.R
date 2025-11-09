#' @title Add panel grid line on qcorrplot
#' @description \code{geom_panel_grid} is mainly used with \code{qcorrplot()}.
#'     function to add a panel grid line on plot region.
#' @param colour,color colour of grid lines.
#' @param linewidth width of grid lines.
#' @param size `r lifecycle::badge("deprecated")`
#' @importFrom ggplot2 geom_segment
#' @rdname geom_panel_grid
#' @export
geom_panel_grid <- function(colour = "grey50",
                            linewidth = 0.25,
                            color = NULL,
                            size = deprecated()) {
  if (lifecycle::is_present(size)) {
    deprecate_warn(
      "1.0.0", "ggcor::geom_panel_grid(size = )",
      "ggcor::geom_panel_grid(linewidth = )"
    )
    linewidth <- size
  }
  colour <- color %||% colour
  structure(
    .Data = list(colour = colour, linewidth = linewidth),
    class = "GeomPanelGrid"
  )
}

#' @export
S7::method(
  update_ggplot,
  list(S7::new_S3_class("GeomPanelGrid"), class_ggplot)
) <- function(object, plot, ...) {
  if (!is_qcorrplot(plot)) {
    cli_abort("`geom_dia_label()` only works for {.cls qcorrplot} object")
  }

  object <- geom_segment(
    aes(
      x = !!sym("x"),
      y = !!sym("y"),
      xend = !!sym("xend"),
      yend = !!sym("yend")
    ),
    data = get_grid_data(plot$data),
    colour = object$colour, linewidth = object$linewidth,
    inherit.aes = FALSE
  )
  plot + object
}

#' @noRd
get_grid_data <- function(md) {
  n <- length(col_names(md))
  m <- length(row_names(md))
  type <- attr(md, "type")
  diag <- attr(md, "diag")

  if (type == "full") {
    xx <- c(0:n + 0.5, rep_len(0.5, m + 1))
    yy <- c(rep_len(0.5, n + 1), 0:m + 0.5)
    xxend <- c(0:n + 0.5, rep_len(n + 0.5, m + 1))
    yyend <- c(rep_len(m + 0.5, n + 1), 0:m + 0.5)
  } else if (type == "upper") {
    if (diag) {
      xx <- c(0:n + 0.5, c(n:1 - 0.5, 0.5))
      yy <- c(c(m:1 - 0.5, 0.5), 0:m + 0.5)
      xxend <- c(0:n + 0.5, rep_len(n + 0.5, m + 1))
      yyend <- c(rep_len(m + 0.5, n + 1), 0:m + 0.5)
    } else {
      xx <- c(1:n + 0.5, c(n:2 - 0.5, 1.5))
      yy <- c(c(m:2 - 0.5, 1.5), 1:m + 0.5)
      xxend <- c(1:n + 0.5, rep_len(n + 0.5, m))
      yyend <- c(rep_len(m + 0.5, n), 1:m + 0.5)
    }
  } else {
    if (diag) {
      xx <- c(0:n + 0.5, rep_len(0.5, m + 1))
      yy <- c(rep_len(0.5, n + 1), 0:m + 0.5)
      xxend <- c(0:n + 0.5, c(n + 0.5, n:1 + 0.5))
      yyend <- c(c(m + 0.5, m:1 + 0.5), 0:m + 0.5)
    } else {
      xx <- c(1:n - 0.5, rep_len(0.5, m))
      yy <- c(rep_len(0.5, n), 1:m - 0.5)
      xxend <- c(1:n - 0.5, c(n - 0.5, n:2 - 0.5))
      yyend <- c(c(m - 0.5, m:2 - 0.5), 1:m - 0.5)
    }
  }
  data_frame0(x = xx, y = yy, xend = xxend, yend = yyend)
}
