#' Create the default qcorrplot theme
#' @title Qcorrplot theme
#' @param ... extra params passing to \code{\link[ggplot2]{theme}}.
#' @return `gg` theme object.
#' @rdname theme_corrplot
#' @author Hou Yun
#' @export
theme_corrplot <- function(...) {
  theme(
    axis.ticks = element_blank(),
    axis.text = element_text(size = 10.5, colour = "black"),
    axis.line = element_blank(),
    axis.text.x.top = element_text(angle = 90, hjust = 0, vjust = 0.5),
    axis.text.x.bottom = element_text(angle = 90, hjust = 1, vjust = 0.5),
    panel.background = element_blank(),
    ...
  )
}
