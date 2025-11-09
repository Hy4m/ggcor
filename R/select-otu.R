#' @title Select OTUs Based on Occurence and Abundance
#' @description Select otus based on occurence and abundance.
#' @param otu OTUs table, should be a data.frame or matrix.
#' @param otu.on.rows logical, if TRUE means OTUs are on rows, and samples are
#' on columns.
#' @param occur.thres threshold value of occurence.
#' @param abund.thres threshold value of abundance.
#' @param reverse provides a indicator of positive or negative selection.
#' @return OTUs table (OTUs is on columns).
#' @author Hou Yun
#' @rdname select_otus
#' @export
select_otus <- function(otu,
                        otu.on.rows = TRUE,
                        occur.thres = 0.5,
                        abund.thres = 0.001,
                        reverse = FALSE) {
  check_data_frame(otu)
  check_bool(otu.on.rows)

  if (otu.on.rows) {
    otu <- as.data.frame(t(otu))
  }

  not.all.is.zero <- purrr::map_dbl(otu, sum) > 0
  otu <- otu[not.all.is.zero]
  if (empty(otu)) {
    cli_abort("'otu' table is empty or all otus is zero.")
  }

  if (isFALSE(reverse) || is.null(reverse)) {
    reverse.occur <- reverse.abund <- FALSE
  } else {
    if (isTRUE(reverse)) {
      reverse.occur <- reverse.abund <- TRUE
    } else {
      reverse <- tolower(reverse)
      if (any(grepl("abund", reverse, fixed = TRUE))) {
        reverse.abund <- TRUE
      } else {
        reverse.abund <- FALSE
      }

      if (any(grepl("occur", reverse, fixed = TRUE))) {
        reverse.occur <- TRUE
      } else {
        reverse.occur <- FALSE
      }
    }
  }

  id.occur <- id.abund <- vec_rep(TRUE, length(otu))
  if (!is.null(occur.thres)) {
    occur <- colSums(otu > 0, na.rm = TRUE) / nrow(otu)

    if (!reverse.occur) {
      id.occur <- occur >= occur.thres
    } else {
      id.occur <- occur <= occur.thres
    }
  }

  if (!is.null(abund.thres)) {
    abund <- colSums(otu, na.rm = TRUE) / sum(otu, na.rm = TRUE)

    if (!reverse.abund) {
      id.abund <- abund >= abund.thres
    } else {
      id.abund <- abund <= abund.thres
    }
  }

  otu[, id.occur & id.abund, drop = FALSE]
}
