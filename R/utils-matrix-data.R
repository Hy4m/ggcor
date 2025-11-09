#' Helper function for matrix_data object
#' @title Helper function
#' @param md a md_tbl object.
#' @param value a valid value for dimension names.
#' @param type one of:
#'   - **`"full"`** (default): keep all elements of matrix.
#'   - **`"upper"`**: keep the elements of the upper triangular portion of the
#'   matrix, and only works for symmetric matrices.
#'   - **`"lower"`**: keep the elements of the lower triangular portion of the
#'   matrix, and only works for symmetric matrices.
#'
#' @param diag logical, if TRUE (default) will keep the diagonal of matrix data.
#' @param ... other parameters.
#' @rdname Helper_function
#' @author Hou Yun
#' @export
row_names <- function(md) {
  stopifnot(is_md_tbl(md) || is_matrix_data(md))

  attr(md, "row_names")
}

#' @rdname Helper_function
#' @export
`row_names<-` <- function(md, value) {
  stopifnot(is_md_tbl(md) || is_matrix_data(md))
  check_character(value, allow_null = TRUE)

  ## check if all .rownames in value
  if (is_md_tbl(md)) {
    if (nrow(md) > 0 && !all(md$.rownames %in% value)) {
      cli_abort("{.arg value} must contain all elements of {.field .rownames} column")
    }

    attr(md, "row_names") <- value
  } else {
    md <- unclass(md)
    if (length(md) > 0) {
      if (nrow(md[[1]]) >= 1L && !all(rownames(md[[1]]) %in% value)) {
        cli_abort("{.arg value} must contain all elements of {.field rownames}")
      }
      md <- lapply(md, function(m) m[value, , drop = FALSE])
    }

    md <- matrix_data(!!!md, .keep = "first")
  }

  md
}

#' @rdname Helper_function
#' @export
col_names <- function(md) {
  stopifnot(is_md_tbl(md) || is_matrix_data(md))

  attr(md, "col_names")
}

#' @rdname Helper_function
#' @export
`col_names<-` <- function(md, value) {
  stopifnot(is_md_tbl(md) || is_matrix_data(md))
  check_character(value, allow_null = TRUE)

  ## check if all .rownames in value
  if (is_md_tbl(md)) {
    if (nrow(md) > 0 && !all(md$.colnames %in% value)) {
      cli_abort("{.arg value} must contain all elements of {.field .colnames} column")
    }

    attr(md, "col_names") <- value
  } else {
    md <- unclass(md)
    if (length(md) > 0) {
      if (ncol(md[[1]]) >= 1L && !all(colnames(md[[1]]) %in% value)) {
        cli_abort("{.arg value} must contain all elements of {.field rownames}")
      }
      md <- lapply(md, function(m) m[, value, drop = FALSE])
    }

    md <- matrix_data(!!!md, .keep = "first")
  }

  md
}

#' @rdname Helper_function
#' @export
nrows <- function(md) {
  stopifnot(is_md_tbl(md) || is_matrix_data(md))

  length(attr(md, "row_names"))
}

#' @rdname Helper_function
#' @export
ncols <- function(md) {
  stopifnot(is_md_tbl(md) || is_matrix_data(md))

  length(attr(md, "col_names"))
}

#' @rdname Helper_function
#' @export
is_matrix_data <- function(md) {
  inherits(md, "matrix_data")
}

#' @rdname Helper_function
#' @export
is_md_tbl <- function(md) {
  inherits(md, "md_tbl")
}

#' @rdname Helper_function
#' @export
extract_upper <- function(md, diag = TRUE) {
  stopifnot(is_md_tbl(md))
  check_bool(diag)

  row_names <- row_names(md)
  col_names <- col_names(md)

  if (!identical(row_names, col_names) ||
    any(empty(row_names), empty(col_names))) {
    cli_abort("{.fn extract_upper} only works for symmetric matrices.")
  }

  n <- nrows(md)
  x <- match(md$.rownames, rev(row_names))
  y <- match(md$.colnames, col_names)
  if (diag) {
    row_id <- ((x + y) >= (n + 1))
  } else {
    row_id <- ((x + y) > (n + 1))
  }
  md <- dplyr::filter(md, row_id)

  attr(md, "type") <- "upper"
  attr(md, "diag") <- diag
  md
}

#' @rdname Helper_function
#' @export
extract_lower <- function(md, diag = TRUE) {
  stopifnot(is_md_tbl(md))
  check_bool(diag)

  row_names <- row_names(md)
  col_names <- col_names(md)

  if (!identical(row_names, col_names) ||
    any(empty(row_names), empty(col_names))) {
    cli_abort("{.fn extract_upper} only works for symmetric matrices.")
  }

  n <- nrows(md)
  x <- match(md$.rownames, rev(row_names))
  y <- match(md$.colnames, col_names)

  if (diag) {
    row_id <- ((x + y) <= (n + 1))
  } else {
    row_id <- ((x + y) < (n + 1))
  }
  md <- dplyr::filter(md, row_id)

  attr(md, "type") <- "lower"
  attr(md, "diag") <- diag

  md
}

#' @rdname Helper_function
#' @export
extract_diag <- function(md) {
  stopifnot(is_md_tbl(md))

  row_names <- row_names(md)
  col_names <- col_names(md)

  if (!identical(row_names, col_names) ||
    any(empty(row_names), empty(col_names))) {
    cli_abort("{.fn extract_upper} only works for symmetric matrices.")
  }

  n <- nrows(md)
  x <- match(md$.rownames, rev(row_names))
  y <- match(md$.colnames, col_names)

  row_id <- ((x + y) == (n + 1))
  dplyr::filter(md, row_id)
}

#' @rdname Helper_function
#' @export
trim_diag <- function(md) {
  stopifnot(is_md_tbl(md))

  row_names <- row_names(md)
  col_names <- col_names(md)

  if (!identical(row_names, col_names) ||
    any(empty(row_names), empty(col_names))) {
    cli_abort("{.fn extract_upper} only works for symmetric matrices.")
  }

  n <- nrows(md)
  x <- match(md$.rownames, rev(row_names))
  y <- match(md$.colnames, col_names)

  row_id <- ((x + y) != (n + 1))
  dplyr::filter(md, row_id)
}

#' @rdname Helper_function
#' @export
filter_func <- function(..., type = "full", diag = FALSE) {
  type <- arg_match0(type, c("full", "upper", "lower", "diag"))
  check_bool(diag)

  function(data) {
    stopifnot(is_md_tbl(data))
    data <- switch(type,
      full = if (isTRUE(diag)) data else trim_diag(data),
      upper = extract_upper(data, diag),
      lower = extract_lower(data, diag),
      diag = extract_diag(data)
    )
    dplyr::filter(data, ...)
  }
}

#' @param keep.diag logical. `TRUE` means do not remove matrix diagonals.
#' @param keep_diag `r lifecycle::badge("deprecated")`
#' @rdname Helper_function
#' @export
trim_duplicate <- function(md, keep.diag = FALSE, keep_diag = deprecated()) {
  stopifnot(is_md_tbl(md))

  if (lifecycle::is_present(keep_diag)) {
    deprecate_warn(
      "1.0.0", "ggcor::trim_duplicate(keep_diag = )",
      "ggcor::trim_duplicate(keep.diag = )"
    )
    keep.diag <- keep_diag
  }
  check_bool(keep.diag)

  if (empty(md)) {
    return(md)
  }

  orders <- md$.rownames >= md$.colnames
  keep_id <- !duplicated(paste(ifelse(orders, md$.rownames, md$.colnames),
    ifelse(orders, md$.colnames, md$.rownames),
    sep = "-"
  ))

  if (keep.diag) {
    keep_id <- keep_id | (md$.rownames == md$.colnames)
  }
  md[keep_id, , drop = FALSE]
}

#' @param keep.shape logical. The output remains symmetric if
#' the input matrix is symmetric.
#' @param keep_shape `r lifecycle::badge("deprecated")`
#' @rdname Helper_function
#' @export
simplify <- function(md, keep.shape = TRUE, keep_shape = deprecated()) {
  stopifnot(is_md_tbl(md))

  if (lifecycle::is_present(keep_shape)) {
    deprecate_warn(
      "1.0.0", "ggcor::trim_duplicate(keep_shape = )",
      "ggcor::trim_duplicate(keep.shape = )"
    )
    keep.shape <- keep_shape
  }
  check_bool(keep.shape)

  if (empty(md)) {
    attr(md, "row_names") <- NULL
    attr(md, "col_names") <- NULL

    return(md)
  }

  rnms <- attr(md, "row_names")
  cnms <- attr(md, "col_names")
  if (!identical(rnms, cnms)) {
    keep.shape <- FALSE
  }

  if (keep.shape) {
    row_and_cols <- vec_unique(c(md$.rownames, md$.conames))
    attr(md, "row_names") <- rnms[rnms %in% row_and_cols]
    attr(md, "col_names") <- cnms[cnms %in% row_and_cols]
  } else {
    rnms <- vec_unique(md$.rownames)
    cnms <- vec_unique(md$.colnames)
    attr(md, "row_names") <- rnms
    attr(md, "col_names") <- cnms
    if (!identical(rnms, cnms)) {
      attr(md, "type") <- "full"
      attr(md, "diag") <- TRUE
    }
  }
  md
}

#' @export
as.data.frame.md_tbl <- function(x, ...) {
  x <- unclass(x)
  data_frame0(!!!x)
}


#' @export
`$<-.md_tbl` <- function(x, i, value) {
  if (i %in% c(".rownames", ".colnames")) {
    cli::cli_abort(c("Column {.field {i}} is not allowed to be modified manually."))
  }

  NextMethod()
}

#' @export
`[[<-.md_tbl` <- function(x, i, j, value) {
  colargs <- if (nargs() < 4L) i else j
  colargs <- setNames(names(x), names(x))[colargs]

  if (any(colargs %in% c(".rownames", ".colnames"))) {
    cli::cli_abort(c("Column {.field {colargs}} is not allowed to be modified manually."))
  }

  NextMethod()
}

#' @export
`$<-.matrix_data` <- function(x, i, value) {
  if (missing(i) || length(i) != 1 || !is.character(i)) {
    cli_abort("incorrect number of subscripts")
  }

  value <- safe_as_matrix(value)
  if (!has_rowname(value) || !has_colname(value)) {
    cli_abort("{.arg value} must have rownames and colnames")
  }

  oldattr <- attributes(x)
  x <- unclass(x)
  x[[i]] <- value

  ## remove NULL
  null <- vapply(x, is.null, logical(1), USE.NAMES = FALSE)
  x <- x[!null]
  x <- matrix_data(!!!x, .keep = "first", .quietly = TRUE)

  oldattr <- oldattr[setdiff(names(oldattr), c("row_names", "col_names"))]
  inject(structure(.Data = x, !!!oldattr))
}

#' @export
`[[<-.matrix_data` <- function(x, i, value) {
  if (missing(i) || length(i) != 1 || (!is.numeric(i) && !is.character(i))) {
    cli_abort("incorrect number of subscripts")
  }

  value <- safe_as_matrix(value)
  if (!has_rowname(value) || !has_colname(value)) {
    cli_abort("{.arg value} must have rownames and colnames")
  }

  oldattr <- attributes(x)
  x <- unclass(x)
  x[[i]] <- value

  ## remove NULL
  null <- vapply(x, is.null, logical(1), USE.NAMES = FALSE)
  x <- x[!null]
  x <- matrix_data(!!!x, .keep = "first", .quietly = TRUE)

  oldattr <- oldattr[setdiff(names(oldattr), c("row_names", "col_names"))]
  inject(structure(.Data = x, !!!oldattr))
}

#' @export
t.md_tbl <- function(x) {
  oldattr <- attributes(x)
  x <- unclass(x)
  x <- rename(x, ".rownames" = ".colnames", ".colnames" = ".rownames")

  nm <- names(oldattr)
  names(oldattr)[grepl("^row_", nm)] <- gsub("^(row_)(.+)", "col_\\2", nm[grepl("^row_", nm)])
  names(oldattr)[grepl("^col_", nm)] <- gsub("^(col_)(.+)", "row_\\2", nm[grepl("^col_", nm)])
  oldattr$names <- names(x)

  inject(structure(.Data = x, !!!oldattr))
}

#' @export
t.matrix_data <- function(x) {
  oldattr <- attributes(x)
  nm <- names(oldattr)
  names(oldattr)[grepl("^row_", nm)] <- gsub("^(row_)(.+)", "col_\\2", nm[grepl("^row_", nm)])
  names(oldattr)[grepl("^col_", nm)] <- gsub("^(col_)(.+)", "row_\\2", nm[grepl("^col_", nm)])
  if (length(x) == 0) {
    x <- set_attr(x, !!!oldattr)
    return(x)
  }

  x <- unclass(x)
  x <- lapply(x, t)
  inject(structure(.Data = x, !!!oldattr))
}

#' @noRd
set_attr <- function(x, ...) {
  attrs <- list2(...)
  if (length(attrs) == 0) {
    return(x)
  }

  if (!is_named(attrs)) {
    cli_abort("All attributes should be named.")
  }
  for (nm in names(attrs)) {
    attr(x, nm) <- attrs[[nm]]
  }
  x
}

#' @export
dimnames.matrix_data <- function(x, ...) {
  list(
    attr(x, "row_names"),
    attr(x, "col_names")
  )
}

#' @export
dimnames.md_tbl <- function(x, ...) {
  list(
    attr(x, "row_names"),
    attr(x, "col_names")
  )
}
