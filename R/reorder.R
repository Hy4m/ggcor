#' @title Re-sorting Matrix Data
#' @description Resort matrix data by "hclust", "dendrogram", and so on.
#' @param x matrix data.
#' @param by.rows,by.cols method of reorder, default is "hclust".
#' @param dist.fun a function to calculute distance matrix.
#' @param by the index of the matrix to be reordered.
#' @param ... other parameters.
#' @return same object as `x`.
#' @author Hou Yun
#' @rdname reorder_by
#' @export
reorder_by <- function(x, ...) {
  UseMethod("reorder_by")
}

#' @rdname reorder_by
#' @export
reorder_by.matrix <- function(x,
                              by.rows = "hclust",
                              by.cols = "hclust",
                              dist.fun = dist_func(),
                              ...) {
  if (identical(by.rows, "none") && identical(by.cols, "none")) {
    return(x)
  }

  if (identical(by.rows, "none")) {
    by.rows <- seq_len(nrow(x))
  } else {
    by.rows <- check_by(
      by = by.rows,
      name = rownames(x),
      allow_hclust = TRUE,
      call_arg = "by.rows"
    )
  }
  if (identical(by.cols, "none")) {
    by.cols <- seq_len(ncol(x))
  } else {
    by.cols <- check_by(
      by = by.cols,
      name = colnames(x),
      allow_hclust = TRUE,
      call_arg = "by.cols"
    )
  }

  ## get row order
  if (identical(by.rows, "hclust")) {
    by.rows <- stats::hclust(dist.fun(x))
  } else if (inherits(by.rows, "dist")) {
    by.rows <- hclust(by.rows, ...)
  } else if (inherits(by.rows, "dendrogram")) {
    by.rows <- stats::as.hclust(by.rows)
  }

  if (inherits(by.rows, "numeric") || inherits(by.rows, "character")) {
    row_ord <- by.rows
  } else {
    row_ord <- get_order(by.rows, name = rownames(x))
  }

  ## get col order
  if (identical(by.cols, "hclust")) {
    by.cols <- stats::hclust(dist.fun(t(x)))
  } else if (inherits(by.cols, "dist")) {
    by.cols <- hclust(by.cols, ...)
  } else if (inherits(by.cols, "dendrogram")) {
    by.cols <- stats::as.hclust(by.cols)
  }

  if (inherits(by.cols, "numeric") || inherits(by.cols, "character")) {
    col_ord <- by.cols
  } else {
    col_ord <- get_order(by.cols, name = colnames(x))
  }

  x <- x[row_ord, col_ord, drop = FALSE]

  if (inherits(by.rows, "hclust") || inherits(by.rows, "ggtree")) {
    attr(x, "row_tree") <- by.rows
  }
  if (inherits(by.cols, "hclust") || inherits(by.cols, "ggtree")) {
    attr(x, "col_tree") <- by.cols
  }
  x
}

#' @rdname reorder_by
#' @export
reorder_by.correlate <- function(x,
                                 by.rows = "hclust",
                                 by.cols = "hclust",
                                 dist.fun = NULL,
                                 ...) {
  r <- x$r
  is_symmet <- identical(rownames(r), colnames(r))

  if (identical(by.rows, "hclust")) {
    if (is_symmet) {
      if (is.null(dist.fun)) {
        by.rows <- stats::as.dist(1 - r)
      } else {
        by.rows <- dist.fun(r)
      }
    } else {
      dist.fun <- dist.fun %||% dist_func()
      by.rows <- dist.fun(r)
    }
  }

  if (identical(by.cols, "hclust")) {
    if (is_symmet) {
      if (is.null(dist.fun)) {
        by.cols <- stats::as.dist(1 - t(r))
      } else {
        by.cols <- dist.fun(t(r))
      }
    } else {
      dist.fun <- dist.fun %||% dist_func()
      by.cols <- dist.fun(t(r))
    }
  }

  r <- reorder_by(
    x = r,
    by.rows = by.rows,
    by.cols = by.cols,
    dist.fun = dist.fun,
    ...
  )

  rnm <- rownames(r)
  cnm <- colnames(r)
  for (ii in names(x)) {
    if (is.null(x[[ii]])) next
    x[[ii]] <- x[[ii]][rnm, cnm, drop = FALSE]
  }
  attr(x, "row_tree") <- attr(r, "row_tree")
  attr(x, "col_tree") <- attr(r, "col_tree")
  x
}

#' @rdname reorder_by
#' @export
reorder_by.matrix_data <- function(x,
                                   by.rows = "hclust",
                                   by.cols = "hclust",
                                   dist.fun = dist_func(),
                                   by = 1,
                                   ...) {
  if (length(x) == 0) {
    return(x)
  }

  mat <- reorder_by(
    x = x[[by]],
    by.rows = by.rows,
    by.cols = by.cols,
    dist.fun = dist.fun,
    ...
  )
  oldattr <- attributes(x)
  x <- unclass(x)
  rnm <- rownames(mat)
  cnm <- colnames(mat)
  for (ii in seq_along(x)) {
    if (is.null(x[[ii]])) next
    x[[ii]] <- x[[ii]][rnm, cnm, drop = FALSE]
  }

  oldattr$row_tree <- attr(mat, "row_tree")
  oldattr$col_tree <- attr(mat, "col_tree")
  oldattr$row_names <- rownames(mat)
  oldattr$col_names <- colnames(mat)

  inject(structure(.Data = x, !!!oldattr))
}

#' @rdname reorder_by
#' @export
reorder_by.md_tbl <- function(x,
                              by.rows = "none",
                              by.cols = "none",
                              ...) {
  if (identical(by.rows, "none") && identical(by.cols, "none")) {
    return(x)
  }

  if (identical(by.rows, "none")) {
    by.rows <- seq_len(nrow(x))
  } else {
    by.rows <- check_by(
      by = by.rows,
      name = row_names(x),
      allow_hclust = FALSE,
      call_arg = "by.rows"
    )
  }
  if (identical(by.cols, "none")) {
    by.cols <- seq_len(ncol(x))
  } else {
    by.cols <- check_by(
      by = by.rows,
      name = col_names(x),
      allow_hclust = FALSE,
      call_arg = "by.cols"
    )
  }

  if (inherits(by.rows, "dist")) {
    by.rows <- hclust(by.rows, ...)
  }
  if (inherits(by.rows, "dendrogram")) {
    by.rows <- stats::as.hclust(by.rows, ...)
  }
  if (inherits(by.rows, "ET_md_tbl")) {
    by.rows <- row_names(by.rows)
  }
  if (!is.null(by.rows)) {
    if (inherits(by.rows, "hclust") || inherits(by.rows, "ggtree")) {
      attr(x, "row_tree") <- by.rows
    }
    row_ord <- get_order(by.rows, name = row_names(x))
    attr(x, "row_names") <- row_names(x)[row_ord]
  }

  if (inherits(by.cols, "dist")) {
    by.cols <- hclust(by.cols, ...)
  }
  if (inherits(by.cols, "dendrogram")) {
    by.cols <- stats::as.hclust(by.cols, ...)
  }
  if (inherits(by.cols, "md_tbl")) {
    by.cols <- col_names(by.cols)
  }
  if (!is.null(by.cols)) {
    if (inherits(by.cols, "hclust") || inherits(by.cols, "ggtree")) {
      attr(x, "col_tree") <- by.cols
    }
    col_ord <- get_order(by.cols, name = col_names(x))
    attr(x, "col_names") <- col_names(x)[col_ord]
  }
  x
}
