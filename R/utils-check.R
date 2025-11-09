#' @noRd
check_correlate <- function(x, arg = caller_arg(x), call = caller_env()) {
  if (!is.matrix(x$r)) {
    cli_abort("`r` must be a matrix, not {.cls {obj_type_friendly(x$r)}",
      call = call
    )
  }
  if (!is.null(x$p) && !is.matrix(x$p)) {
    cli_abort("`p` must be NULL or a matrix, not {.cls {obj_type_friendly(x$p)}}",
      call = call
    )
  }

  n_r <- nrow(x$r)
  n_c <- ncol(x$r)
  if (any(n_r == 0, n_c == 0)) {
    cli_abort("`r` is empty.", call = call)
  }
  if (is.null(rownames(x$r)) || length(unique(rownames(x$r))) != n_r ||
    is.null(colnames(x$r)) || length(unique(colnames(x$r))) != n_c) {
    cli_abort("`r` must have unique rownames and colnames.", call = call)
  }

  if (!is.null(x$p)) {
    if (nrow(x$p) != n_r || ncol(x$p) != n_c) {
      cli_abort("`p` must have same rows and columns as `r`.", call = call)
    }

    if (!identical(rownames(x$r), rownames(x$p)) ||
      !identical(colnames(x$r), colnames(x$p))) {
      cli_abort("`p` must have same rownames and colnames as `r`.", call = call)
    }
  }

  x
}


#' @noRd
check_is_qcorrplot <- function(plot) {
  plot_build <- suppressMessages(ggplot_build(plot))

  if (!inherits(plot_build$layout$panel_scales_y[[1]], "ScaleDiscretePosition")) {
    cli_abort("{.fn geom_couple} only works for discrete yaxis.")
  }

  if (!is_qcorrplot(plot)) {
    return(FALSE)
  }

  out <- TRUE
  if (is_qcorrplot(plot)) {
    rnms <- row_names(plot$data)
    ylim <- lapply(plot_build$layout$panel_scales_y, function(scale) scale$breaks)

    if (!all(vapply(ylim, function(x) identical(x, rev(rnms)), logical(1)))) {
      out <- FALSE
    }
  }

  out
}

#' @noRd
check_by <- function(by, name, allow_hclust = TRUE, call_arg = "") {
  if (is.character(by)) {
    if (allow_hclust) {
      if (!identical(by, "hclust") && !identical(sort(by), sort(name))) {
        cli_abort("`{call_arg}` is invalid.")
      }
    } else {
      if (!identical(sort(by), sort(name))) {
        cli_abort("`{call_arg}` is invalid.")
      }
    }
  } else if (inherits(by, "numeric")) {
    if (!identical(as.integer(sort(by)), seq_along(name))) {
      cli_abort("`{call_arg}` is invalid.")
    }
  } else if (!inherits(by, "hclust") && !inherits(by, "dist") &&
    !inherits(by, "dendrogram") && !inherits(by, "ggtree") &&
    !is_md_tbl(by)) {
    cli_abort("`{call_arg}` is invalid.")
  }

  by
}

#' @noRd
check_matrix <- function(x,
                         .keep = "union",
                         arg = caller_call(x),
                         call = caller_env()) {
  if (length(x) == 0) {
    return(x)
  }

  ## check rownames & colnames
  ## should check nrow == 0 or ncol == 0
  rows <- vapply(x, nrow, numeric(1), USE.NAMES = FALSE)
  cols <- vapply(x, ncol, numeric(1), USE.NAMES = FALSE)
  row_is_zero <- rows == 0
  col_is_zero <- cols == 0
  row_named <- vapply(x, has_rowname, logical(1), USE.NAMES = FALSE)
  col_named <- vapply(x, has_colname, logical(1), USE.NAMES = FALSE)


  ## check rownames
  if (all(!row_named)) {
    if (length(vec_unique(rows)) != 1L) {
      cli_abort("each matrix must have same rows",
        call = call
      )
    }

    ## auto set rownames to 1:nrow(m)
    for (ii in seq_along(x)) {
      rownames(x[[ii]]) <- seq_len(nrow(x[[ii]]))
    }
  } else if (any(row_named)) {
    row_named <- ifelse(row_is_zero, TRUE, row_named)
    if (!all(row_named)) {
      cli_abort("Each matrix must have row names.", call = call)
    }
  }

  ## check colnames
  if (all(!col_named)) {
    if (length(vec_unique(cols)) != 1L) {
      cli_abort("each matrix must have same cols",
        call = call
      )
    }

    ## auto set colnames to 1:nrow(m)
    for (ii in seq_along(x)) {
      colnames(x[[ii]]) <- seq_len(ncol(x[[ii]]))
    }
  } else if (any(col_named)) {
    col_named <- ifelse(col_is_zero, TRUE, col_named)
    if (!all(col_named)) {
      cli_abort("Each matrix must have col names.", call = call)
    }
  }

  n <- length(x)
  rnms <- lapply(x, rownames)
  cnms <- lapply(x, colnames)

  ## if all matrix have same row names and column names, we don't need check
  if (length(vec_unique(rnms)) == 1 && length(vec_unique(cnms)) == 1) {
    x <- lapply(x, function(m) m[rnms[[1]], cnms[[1]], drop = FALSE])
    return(x)
  }

  ## handle dimmension
  if (.keep == "union") {
    rnms <- Reduce(union, rnms)
    cnms <- Reduce(union, cnms)
  } else if (.keep == "intersect") {
    rnms <- Reduce(intersect, rnms)
    cnms <- Reduce(intersect, cnms)
  } else if (.keep == "first") {
    rnms <- rnms[[1]]
    cnms <- cnms[[1]]
  } else {
    rnms <- rnms[[n]]
    cnms <- cnms[[n]]
  }

  out <- vector("list", n)

  for (ii in seq_along(x)) {
    if (is.atomic(x[[ii]])) {
      temp <- matrix(rep_len(NA, length(rnms) * length(cnms)),
        nrow = length(rnms),
        ncol = length(cnms), dimnames = list(rnms, cnms)
      )
    } else {
      temp <- matrix(rep_len(list(), length(rnms) * length(cnms)),
        nrow = length(rnms),
        ncol = length(cnms), dimnames = list(rnms, cnms)
      )
    }

    replaced_rnms <- intersect(rnms, rownames(x[[ii]]))
    replaced_cnms <- intersect(cnms, colnames(x[[ii]]))
    out[[ii]] <- `[<-`(
      temp, replaced_rnms, replaced_cnms,
      x[[ii]][replaced_rnms, replaced_cnms, drop = FALSE]
    )
  }

  names(out) <- names(x)
  out
}
