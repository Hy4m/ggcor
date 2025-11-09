#' Helper for Mark
#' @description Helper functions for formatting text.
#' @param x numeric or character.
#' @inheritParams base::format
#' @param rename logical. If `TRUE`, `HTML` attributes will be converted to standard
#' `ggplot2` aesthetic.
#' @param sub,sup character of superscript and subscript.
#' @param output one of "expression" or "richtext".
#' @param ... attributes for wrapping.
#' @rdname text
#' @export
#' @keywords internal
fnum <- function(x, digits = 3, nsmall = 3) {
  if (!is.numeric(x)) {
    cli_abort("{.arg x} must be numeric.")
  }

  format(round(x, digits), digits = digits, nsmall = nsmall)
}

#' @rdname text
#' @export
#' @keywords internal
fspan <- function(x, ..., rename = TRUE) {
  dots <- list2(...)
  if (length(names(dots)) != length(dots) || any(names(dots) == "")) {
    cli_abort("Each element of {.arg ...} must be named.")
  }

  if (length(dots) == 0 || length(x) == 0) {
    return(paste0("<span>", x, "</span>"))
  }

  if (isTRUE(rename)) {
    new <- list(
      "color" = "colour", "font-size" = "size",
      "font-face" = "fontface", "font-family" = "family"
    )
    new <- new[unname(unlist(new)) %in% names(dots)]
    dots <- inject(rename(dots, !!!new))
  }

  if ("font-size" %in% names(dots) && is.numeric(dots[["font-size"]])) {
    dots[["font-size"]] <- paste0(round(dots[["font-size"]] * .pt, 1), "pt")
  }

  nm <- names(dots)
  data <- data_frame0(label = x, !!!dots)

  vapply(split(data, seq_len(nrow(data))), function(row) {
    paste0(
      "<span style='", paste(nm, unlist(row[nm]), sep = ":", collapse = "; "),
      "'>", row$label, "</span>"
    )
  }, character(1), USE.NAMES = FALSE)
}

#' @rdname text
#' @export
#' @keywords internal
fsub <- function(x, sub = "", output = "expression") {
  output <- arg_match0(output, c("expression", "richtext"))

  if (identical(output, "expression")) {
    paste0(x, "[", sub, "]")
  } else {
    paste0(x, "<sub>", sub, "</sub>")
  }
}

#' @rdname text
#' @export
#' @keywords internal
fsup <- function(x, sup = "", output = "expression") {
  output <- arg_match0(output, c("expression", "richtext"))

  if (identical(output, "expression")) {
    paste0(x, "^{", sup, "}")
  } else {
    paste0(x, "<sup>", sub, "</sup>")
  }
}
