#' Significant Marks
#'
#' @description layer function to add significant marks on a plot.
#'
#' @param geom one of "text", "label", "richtext" or "textbox".
#' @param template template of mark.
#' @param sig.level significance level.
#' @param mark significance mark, must be matched with `sig.level`.
#' @param sep a character string to separate the number and mark symbols.
#' @param sig.thres if not NULL, just when `pvalue` is not larger than `sig.thres`
#' will be ploted.
#' @param .open,.close `?glue::glue` see more information.
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_text
#' @section Aesthetics:
#' `geom_mark()` understands the following aesthetics (required aesthetics are in bold):
#'   - **`x`**
#'   - **`y`**
#'   - **`r`**
#'   - `pvalue`
#'   - `alpha`
#'   - `colour`
#'   - `fill` (when `geom` is one of "label", "richtext" or "textbox")
#'   - `size` (when `geom` is not "textbox")
#'   - `angle`
#'   - `hjust`
#'   - `vjust`
#'   - `family`
#'   - `fontface`
#'   - `fontface`
#'   - `lineheight`
#'   - `text.colour` (when `geom` is one of "richtext" or "textbox")
#'   - `label.colour` (when `geom = "richtext"`)
#'   - `label.size` (when `geom = "richtext"`)
#'   - `halign` (when `geom = "textbox"`)
#'   - `valign` (when `geom = "textbox"`)
#'   - `box.colour` (when `geom = "textbox"`)
#'   - `box.size` (when `geom = "textbox"`)
#'   - `orientation` (when `geom = "textbox"`)

#' @rdname geom_mark
#' @export
#' @examples
#' library(ggplot2)
#' m <- correlate(mtcars) |>
#'   as_md_tbl() |>
#'   trim_diag()
#'
#' ## set corrplot style
#' set_corrplot_style()
#'
#' ## default mark style
#' qcorrplot(m) +
#'   geom_tile() +
#'   geom_mark()
#'
#' ## only mark
#' qcorrplot(m) +
#'   geom_tile() +
#'   geom_mark(template = "{mark}",
#'             sig.thres = 0.05)
#'
#' ## r supremum of pvalue
#' qcorrplot(m) +
#'   geom_tile() +
#'   geom_mark(template = "{fnum(r, 3, 3)}^\"{fnum(pvalue, 2, 2)}\"",
#'             parse = TRUE)
#'
#' ## r in first line and pvalue in second line
#' qcorrplot(m) +
#'   geom_tile() +
#'   geom_mark(template = "{fnum(r, 3, 3)}\n({fnum(pvalue, 2, 2)})")
#'
#' ## use ggtext
#' if (FALSE) { ## not run
#'   template <- "{fnum(r)}<br>({fspan(fnum(pvalue, 2, 2), color = 'red')})"
#'   qcorrplot(m) +
#'     geom_tile() +
#'     geom_mark(template = template,
#'               fill = NA,
#'               colour = NA,
#'               text.colour = "black",
#'               geom = "richtext")
#' }
#' 
#' set_default_style()
geom_mark <- function(mapping = NULL,
                      data = NULL,
                      stat = "identity",
                      position = "identity",
                      ...,
                      geom = "text",
                      template = NULL,
                      sig.level = c(0.05, 0.01, 0.001),
                      mark = c("*", "**", "***"),
                      sep = "",
                      sig.thres = NULL,
                      parse = FALSE,
                      .open = "{",
                      .close = "}",
                      na.rm = FALSE,
                      show.legend = NA,
                      inherit.aes = TRUE) {
  geom <- arg_match0(geom, c("text", "label", "richtext", "textbox",
                             "geom_text", "geom_label", "geom_richtext",
                             "geom_textbox"))
  if (!grepl("^geom_", geom)) geom <- paste0("geom_", geom)
  if (geom %in% c("geom_richtext", "geom_textbox") && !is.null(template)) {
    template <- gsub("\n", "<br>",template, fixed = TRUE)
  }
  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GEOMMARK(geom = geom),
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      template = template,
      parse = parse,
      sig.level = sig.level,
      mark = mark,
      sep = sep,
      sig.thres = sig.thres,
      .open = .open,
      .close = .close,
      na.rm = na.rm,
      ...
    )
  )
}

#' @noRd
sig_mark <- function(pvalue,
                     sig.level = c(0.05, 0.01, 0.001),
                     mark = c("*", "**", "***")) {
  if (length(pvalue) == 0) {
    return(NULL)
  }

  if (!is.numeric(pvalue)) {
   cli_abort("{.arg pvalue} must be numeric.")
  }

  ord <- order(sig.level)
  sig.level <- sig.level[ord]
  mark <- mark[ord]
  brks <- c(0, sig.level, 1)
  lbs <- c(mark, "")
  pp <- cut(pvalue, breaks = brks, labels = lbs, include.lowest = FALSE,
            right = TRUE)
  ifelse(pvalue == 0, mark[1], as.character(pp))
}

#' @noRd
label_mark <- function(data,
                       template = NULL,
                       sep = "",
                       sig.level = c(0.05, 0.01, 0.001),
                       mark = c("*", "**", "***"),
                       ...) {
  if (!"pvalue" %in% names(data)) {
    template <- template %||% "{fnum(r, digits = 3, nsmall = 3)}"
  } else {
    template <- template %||% "{fnum(r, digits = 3, nsmall = 3)}{sep}{mark}"
  }

  data$mark <- sig_mark(pvalue = data$pvalue, sig.level = sig.level,
                        mark = mark)

  glue::glue_data(data, template, ...)
}

#' @keywords internal
GEOMMARK <- function(geom = "text") {
  if (geom %in% c("geom_richtext", "geom_textbox")) {
    check_installed("ggtext", reason = "for `geom_mark()`")
  }

  parent <- switch (geom,
                    "geom_text" = ggplot2::GeomText,
                    "geom_label" = ggplot2::GeomLabel,
                    "geom_richtext" = ggtext::GeomRichtext,
                    "geom_textbox" = ggtext::GeomTextBox)

  default_aes <- aes_modify(parent$default_aes, aes(pvalue = NULL))

  ggproto(
    "GeomMark", parent,
    required_aes = c("x", "y", "r"),
    default_aes = default_aes,
    draw_panel = function(data,
                          panel_params,
                          coord,
                          template = NULL,
                          sig.level = c(0.05, 0.01, 0.001),
                          mark = c("*", "**", "***"),
                          sig.thres = NULL,
                          sep = "",
                          parse = FALSE,
                          .open = "{",
                          .close = "}",
                          na.rm = FALSE) {
      ## should test data is null
      if (!empty(data) && !is.null(sig.thres) && "pvalue" %in% names(data) ) {
        data <- data[data$pvalue <= sig.thres, , drop = FALSE]
      }

      if(empty(data)) {
        return(zeroGrob())
      }

      data$label <- label_mark(data = data,
                               template = template,
                               sep = sep,
                               sig.level = sig.level,
                               mark = mark,
                               .open = .open,
                               .close = .close)

      if (geom %in% c("geom_richtext", "geom_textbox")) {
        parent$draw_panel(data, panel_params, coord, na.rm = na.rm)
      } else {
        parent$draw_panel(data, panel_params, coord, parse = parse, na.rm = na.rm)
      }
    },
    draw_key = parent$draw_key
  )
}
