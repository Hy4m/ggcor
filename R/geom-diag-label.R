#' @title Add diagonal label on qcorrplot
#' @description \code{geom_diag_label} only works for \code{qcorrplot()}, and
#' be used to add diagnoal labels on correct position.
#' @param geom one of "text", "label" or "richtext" (needs `ggtext` package).
#' @param ... extra parameters passing to layer function.
#' @rdname geom_diag_label
#' @author Hou Yun
#' @export
#' @examples
#' qcorrplot(correlate(mtcars)) + geom_diag_label()
geom_diag_label <- function(..., geom = "text") {
  check_string(geom)
  structure(
    .Data = list(
      geom = geom,
      params = list2(...)
    ),
    class = "GeomDiagLabel"
  )
}

#' @export
S7::method(
  update_ggplot,
  list(S7::new_S3_class("GeomDiagLabel"), class_ggplot)
) <- function(object, plot, ...) {
  if (!is_qcorrplot(plot)) {
    cli_abort("`geom_dia_label()` only works for {.cls qcorrplot} object")
  }
  md <- plot@data
  rnms <- row_names(md)
  cnms <- col_names(md)
  if (!identical(rnms, cnms) || any(is.null(rnms), is.null(cnms))) {
    cli_abort("`geom_diag_label()` only works for symmetric matrices.")
  }

  params <- object$params
  geom_fun <- object$geom
  label <- cnms

  ## handle layer function
  if (!grepl("^geom_", geom_fun)) {
    geom_fun <- paste0("geom_", geom_fun)
  }
  if (geom_fun %in% c("geom_richtext", "geom_textbox")) {
    check_installed("ggtext", reason = "for `geom_diag_label()`")
  }
  geom_fun <- switch(geom_fun,
    "geom_text" = ggplot2::geom_text,
    "geom_label" = ggplot2::geom_label,
    "geom_richtext" = ggtext::geom_richtext,
    "geom_textbox" = ggtext::geom_textbox,
    match.fun(geom_fun)
  )

  data <- data_frame0(
    x = seq_along(rnms),
    y = rev(seq_along(cnms)),
    label = label
  )
  mapping <- aes_modify(
    aes(x = !!sym("x"), y = !!sym("y"), label = !!sym("label")),
    object$params$mapping
  )
  params <- vec_c(object$params, list(
    data = data,
    mapping = mapping, inherit.aes = FALSE
  ))

  plot + do.call(geom_fun, params)
}
