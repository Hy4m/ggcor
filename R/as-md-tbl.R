#' Coerce matrix_data to data frames
#' @title Coerce matrix_data to data frames
#' @param x any \code{R} can be converted to md_tbl.
#' @param byrow a logical value indicating whether arrange the 'spec' columns
#' on y axis.
#' @param type one of:
#'   - **`"full"`** (default): keep all elements of matrix.
#'   - **`"upper"`**: keep the elements of the upper triangular portion of the
#'   matrix, and only works for symmetric matrices.
#'   - **`"lower"`**: keep the elements of the lower triangular portion of the
#'   matrix, and only works for symmetric matrices.
#'
#' @param diag logical, if TRUE (default) will keep the diagonal of matrix data.
#' @param name variable name.
#' @param ... other parameters.
#' @return a tibble object.
#' @importFrom dplyr bind_cols bind_rows
#' @rdname as_md_tbl
#' @author Hou Yun
#' @export
as_md_tbl <- function(x, ...) {
  UseMethod("as_md_tbl")
}

#' @method as_md_tbl matrix_data
#' @rdname as_md_tbl
#' @export
as_md_tbl.matrix_data <- function(x,
                                  ...,
                                  type = "full",
                                  diag = TRUE) {
  type <- arg_match0(type, c("full", "upper", "lower"))
  check_bool(diag)
  is.corr <- if (isTRUE(attr(x, "is_corr"))) TRUE else FALSE
  .rownames <- attr(x, "row_names")
  .colnames <- attr(x, "col_names")

  ## if x is empty matrix_data return empty md_tbl
  if (length(x) == 0) {
    x <- md_tbl(
      r = if (is.corr) numeric(0) else NULL,
      p = if (is.corr) numeric(0) else NULL,
      row_names = .rownames %||% character(0),
      col_names = .colnames %||% character(0),
      type = type,
      diag = diag,
      is.corr = is.corr
    )

    return(x)
  }

  ## BUG: when .rownames and .colnames do not match the matrix?
  value <- data_frame0(!!!lapply(x, as_vector))
  id <- vec_expand_grid(
    .rownames = .rownames,
    .colnames = .colnames,
    .vary = "fastest"
  )
  x <- structure(
    .Data = bind_cols(id, value),
    row_names = .rownames,
    col_names = .colnames,
    row_tree = attr(x, "row_tree"),
    col_tree = attr(x, "col_tree"),
    type = type,
    diag = diag,
    is_corr = is.corr,
    class = c("md_tbl", "tbl_df", "tbl", "data.frame")
  )

  if (type == "upper") {
    x <- extract_upper(x, diag = diag)
  } else if (type == "lower") {
    x <- extract_lower(x, diag = diag)
  } else {
    if (!diag) {
      x <- trim_diag(x)
    }
  }

  x
}

#' @method as_md_tbl mantel_tbl
#' @rdname as_md_tbl
#' @export
as_md_tbl.mantel_tbl <- function(x, byrow = TRUE, ...) {
  check_bool(byrow)

  if (nrow(x) == 0) {
    return(md_tbl(
      r = numeric(0),
      p = numeric(0),
      is.corr = TRUE
    ))
  }

  if (byrow) {
    x <- rename(x, .rownames = "spec", .colnames = "env")
  } else {
    x <- rename(x, .rownames = "env", .colnames = "spec")
  }

  structure(
    .Data = x,
    row_names = unique(x$.rownames),
    col_names = unique(x$.colnames),
    type = "full",
    diag = TRUE,
    is_corr = TRUE,
    class = c("md_tbl", "tbl_df", "tbl", "data.frame")
  )
}

#' @method as_md_tbl easycorrelation
#' @rdname as_md_tbl
#' @export
as_md_tbl.easycorrelation <- function(x,
                                      type = "full",
                                      diag = TRUE,
                                      ...) {
  type <- arg_match0(type, c("full", "upper", "lower"))
  check_bool(diag)

  if (nrow(x) == 0) {
    return(md_tbl(
      r = numeric(0),
      p = numeric(0),
      type = type,
      diag = diag,
      is_corr = TRUE
    ))
  }

  grouped <- inherits(x, "grouped_easycorrelation")
  is_null_data2 <- is.null(attr(x, "data2"))
  .rownames <- unique(x$Parameter1)
  .colnames <- unique(x$Parameter2)

  needed <- intersect(names(x), c(
    "Parameter1", "Parameter2", "r", "p",
    "CI_low", "CI_high", "Group"
  ))
  x <- data_frame0(!!!x[needed])
  if (grouped) {
    x <- rename(x,
      .rownames = "Parameter1", .colnames = "Parameter2",
      .group = "Group"
    )
  } else {
    x <- rename(x, .rownames = "Parameter1", .colnames = "Parameter2")
  }

  if (is_null_data2) {
    if (type %in% c("upper", "lower")) {
      cli::cli_warn("`type = {type}` only works for symmetric matrices.")
    }
    type <- "full"
    diag <- TRUE
  } else {
    .rownames <- .colnames <- c(.rownames, .colnames[length(.colnames)])
    if (type == "full") {
      x <- bind_rows(x, rename(x, .colnames = ".rownames", .rownames = ".colnames"))
    }
    if (type == "lower") {
      x <- rename(x, .colnames = ".rownames", .rownames = ".colnames")
    }

    if (diag) {
      diag_tbl <- data_frame0(
        .rownames = .rownames,
        .colnames = .colnames,
        r = 1,
        p = 0
      )
      if (grouped) {
        n <- length(vec_unique(x$.group))
        id <- rep(seq_along(.rownames), each = n)
        diag_tbl <- diag_tbl[id, ]
        diag_tbl$.group <- rep(unique(x$.group), length(.rownames))
      }
      x <- bind_rows(x, diag_tbl)
    }
  }

  structure(
    .Data = x,
    row_names = .rownames,
    col_names = .colnames,
    type = type,
    diag = diag,
    is_corr = TRUE,
    class = c("md_tbl", "tbl_df", "tbl", "data.frame")
  )
}

#' @method as_md_tbl correlate
#' @rdname as_md_tbl
#' @export
as_md_tbl.correlate <- function(x, ..., type = "full", diag = TRUE) {
  x <- matrix_data(!!!x, ...)
  attr(x, "is_corr") <- TRUE
  as_md_tbl(x, type = type, diag = diag)
}

#' @method as_md_tbl rcorr
#' @rdname as_md_tbl
#' @export
as_md_tbl.rcorr <- function(x, ...) {
  p <- x$P
  diag(p) <- 0
  as_md_tbl(new_correlate(r = x$r, p = p), ...)
}

#' @method as_md_tbl corr.test
#' @rdname as_md_tbl
#' @export
as_md_tbl.corr.test <- function(x, ...) {
  as_md_tbl(new_correlate(r = x$r, p = x$p), ...)
}

#' @param row.var,col.var variable name of row/column id.
#' @param row.names,col.names character, row/column names of matrix.
#' @param is.corr if TRUE, the data will be regarded as the correlation
#' coefficient.
#' @param r.var variable name of correlation coeffient column.
#' @param p.var variable name of p value column.
#' @method as_md_tbl data.frame
#' @rdname as_md_tbl
#' @export
as_md_tbl.data.frame <- function(x,
                                 name = caller_arg(x),
                                 row.var = NULL,
                                 col.var = NULL,
                                 row.names = NULL,
                                 col.names = NULL,
                                 is.corr = FALSE,
                                 r.var = NULL,
                                 p.var = NULL,
                                 type = "full",
                                 diag = TRUE,
                                 ...) {
  check_bool(is.corr)
  check_bool(diag)
  type <- arg_match0(type, c("full", "upper", "lower"))

  row.var <- enquo(row.var)
  col.var <- enquo(col.var)

  if (!quo_is_null(row.var) && quo_is_null(col.var) &&
    !".colnames" %in% names(x)) {
    cli_abort("{.arg col.var} argument is not supplied.")
  } else if (quo_is_null(row.var) && !quo_is_null(col.var) &&
    !".rownames" %in% names(x)) {
    cli_abort("{.arg row.var} argument is not supplied.")
  }

  if (!quo_is_null(row.var) || !quo_is_null(col.var) ||
    (quo_is_null(row.var) && ".rownames" %in% names(x)) ||
    (quo_is_null(col.var) && ".colnames" %in% names(x))) {
    long_fmt <- TRUE
  } else {
    long_fmt <- FALSE
  }

  if (long_fmt) {
    row.var <- if (quo_is_null(row.var)) ".rownames" else as_name(row.var)
    col.var <- if (quo_is_null(col.var)) ".colnames" else as_name(col.var)

    x <- rename(x, .rownames = row.var, .colnames = col.var)

    if (is.corr) {
      if (quo_is_null(r.var) && !"r" %in% names(x)) {
        cli_abort("{.arg r.var} argument is not supplied.")
      }
      r.var <- if (quo_is_null(r.var)) "r" else as_name(r.var)
      x <- rename(x, r = r.var)

      if (!quo_is_null(p.var)) {
        x <- rename(x, p = as_name(p.var))
      }
    }

    .rownames <- row.names %||% vec_unique(x$.rownames)
    .colnames <- row.names %||% vec_unique(x$.colnames)
    .rownames <- .rownames[!is.na(.rownames)]
    col_names <- .colnames[!is.na(.colnames)]

    x <- structure(
      .Data = x,
      row_names = .rownames,
      col_names = .colnames,
      type = "full",
      diag = TRUE,
      is_corr = is.corr,
      class = c("md_tbl", "tbl_df", "tbl", "data.frame")
    )
  } else {
    if (is.corr) {
      x.is.corr <- check_is_corr(as.matrix(x))
      if (x.is.corr) {
        x <- as_md_tbl(new_correlate(r = x), ..., type = type, diag = diag)
      } else {
        x <- as_md_tbl(correlate(x, ...), type = type, diag = diag)
      }
    } else {
      x <- as_md_tbl(matrix_data(!!name := x, ...))
    }
  }

  if (type == "upper") {
    x <- extract_upper(x, diag = diag)
  } else if (type == "lower") {
    x <- extract_lower(x, diag = diag)
  } else {
    if (!diag) {
      x <- trim_diag(x)
    }
  }

  x
}

#' @method as_md_tbl matrix
#' @rdname as_md_tbl
#' @export
as_md_tbl.matrix <- function(x,
                             name = caller_arg(x),
                             is.corr = FALSE,
                             ...) {
  check_bool(is.corr)

  dots <- dots_list(..., .named = TRUE, .homonyms = "last")
  if (is.corr) {
    x <- new_correlate(r = x, p = dots$p)
  } else {
    x <- matrix_data("{name}" := x)
  }

  as_md_tbl(x, ...)
}

#' @method as_md_tbl md_tbl
#' @rdname as_md_tbl
#' @export
as_md_tbl.md_tbl <- function(x, ...) {
  x
}

#' @method as_md_tbl default
#' @rdname as_md_tbl
#' @export
as_md_tbl.default <- function(x, ...) {
  cli_abort("Cannot convert {.cls {obj_type_friendly(x)}} to md_tbl.")
}

#' @noRd
check_is_corr <- function(x) {
  if (!is.matrix(x)) {
    x <- as.matrix(x)
  }

  if (!is.numeric(x)) {
    return(FALSE)
  }

  rnm <- rownames(x)
  cnm <- colnames(x)
  out <- TRUE
  if (!is.null(cnm) && is.null(rnm)) {
    out <- FALSE
  }

  if (is.null(cnm) && !is.null(rnm)) {
    out <- FALSE
  }

  if (any(x > 1) || any(x < -1)) {
    out <- FALSE
  }

  if (identical(rnm, cnm) && !is.null(rnm)) {
    if (isSymmetric(x)) {
      out <- TRUE
    } else {
      out <- FALSE
    }
  }
  if (isTRUE(out)) {
    cli::cli_inform(c("The input data is a correlation matrix"))
  } else {
    cli::cli_inform(c("The input data is not a correlation matrix,",
      i = "will use {.fn correlate} function to calclute correlation."
    ))
  }
  out
}

#' @noRd
md_tbl <- function(...,
                   row.names = NULL,
                   col.names = NULL,
                   type = "full",
                   diag = TRUE,
                   is.corr = FALSE) {
  md <- data_frame0(
    .rownames = character(0),
    .colnames = character(0),
    ...
  )

  structure(md,
    type = type,
    diag = diag,
    row_names = row.names,
    col_names = col.names,
    is_corr = is.corr,
    class = c("md_tbl", "tbl_df", "tbl", "data.frame")
  )
}

#' @noRd
as_vector <- function(x) {
  dim(x) <- NULL
  x
}
