#' @title Adjust p values
#' @description Adjust correlation p values based on user-specified method.
#' @param x a correlate or md_tbl object.
#' @param method adjust method.
#' @param ... other parameters passing on to adjust function.
#' @return a object same as x.
#' @author Hou Yun
#' @rdname adjust_pvalue
#' @export
#' @examples
#' m <- correlate(mtcars)
#' adjust_pvalue(m)
#' 
#' md <- as_md_tbl(m)
#' adjust_pvalue(md)
#' 
adjust_pvalue <- function(x, method = "holm", ...) {
  if (is_md_tbl(x)) {
    if (!attr(x, "is_corr")) {
      cli_abort("{.arg x} should be a {.cls md_tbl} of correlation")
    }
  } else {
    if (!inherits(x, "correlate")) {
      cli_abort("{.arg x} should be a {.cls correlate} object")
    }
  }

  if (!"p" %in% names(x)) {
    return(x)
  }

  method <- arg_match0(method, c("Bonferroni", "Holm", "Hochberg", "SidakSS",
                                 "SidakSD", "BH", "BY", "ABH", "TSBH", "holm",
                                 "hochberg", "hommel", "bonferroni", "fdr", "none"))
  if (method == "none") {
    return(x)
  }

  if (method %in% stats::p.adjust.methods) {
    if (is_md_tbl(x)) {
      adj_p <- stats::p.adjust(x$p, method = method, n = nrows(x) * ncols(x))
    } else {
      adj_p <- stats::p.adjust(x$p, method = method)
    }
  } else {
    check_installed("multtest", reason = "for `adjust_pvalue()`")

    if (is_md_tbl(x)) {
      if (length(x$p) != nrows(x) * ncols(x)) {
        cli_warn("Please adjust p-value before filter.")
      }
    }
    adj_p <- multtest::mt.rawp2adjp(rawp = x$p, proc = method, ...)$adjp[, 2]
  }

  if (is_md_tbl(x)) {
    x$p <- adj_p
  } else {
    x$p[] <- adj_p
  }
  x
}

