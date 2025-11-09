#' Matrix data
#' @title Matrix data
#' @param ... matrix-like object (e.g matrix, data.frame, dist, and so on). Each
#' element should has a unique name, if duplicated, only the last input is
#' preserved.
#' @param .keep one of:
#'   - **`"union"` (default)**: all rows and columns of all elements are merged to
#'   construct a new matrix, and the missing rows/columns are filled with `NA`'s.
#'   - **`"intersect"`**: only the rows and columns that appear in each element
#'   are kept, and the others are automatically deleted.
#'   - **`"first"`**: expand (or delete) other elements based on the first
#'   element's rows and columns, ensuring that all input elements have the same
#'   rows and columns as the first element.
#'   - **`"last"`**: expand (or delete) other elements based on the last
#'   element's rows and columns, ensuring that all input elements have the same
#'   rows and columns as the last element.
#'
#' @param .skip.invalid logical. If `TRUE` will remove invalid elements.
#' @param .keep.type only works for `data.frame` elements. Should be one of:
#'   - `[function]`: a predicate function to be applied to the columns.
#'   - `[character]`: if is "any" (default) means that all columns will be preserved.
#'   In other cases, only columns of the specified type are preserved. For example,
#'   `.keep.type = "numeric"` means that only columns of numerical type in the `data.frame`
#'   are preserved.
#'   - `[logical]`: only columns with `TRUE` are preserved.
#'
#' @param .quietly logical, if `TRUE` will print messages on console.
#' @return a object of matrix_data
#' @rdname matrix_data
#' @author Hou Yun
#' @export
#' @examples
#' ## unnamed inputs are automatically named
#' matrix_data(mtcars)
#' ## equal to
#' matrix_data(mtcars = mtcars)
#'
#' ## align all inputs automatically
#' df <- matrix_data(a = mtcars, b = mtcars[sample(32), sample(11)]) |>
#'   as_md_tbl()
#' identical(df$a, df$b)
#'
matrix_data <- function(...,
                        .keep = "union",
                        .skip.invalid = TRUE,
                        .keep.type = NULL,
                        .quietly = FALSE) {
  .keep <- arg_match0(.keep, c("union", "intersect", "first", "last"))
  check_bool(.skip.invalid)
  check_bool(.quietly)

  dots <- dots_list(...,
    .named = TRUE, .ignore_empty = "all",
    .homonyms = "last", .check_assign = TRUE
  )

  if (length(dots) == 1) {
    if (is.list(dots[[1]]) && !is.data.frame(dots[[1]]) && !is.matrix(dots[[1]])) {
      dots <- dots[[1]]
    }
  }

  valid <- vapply(dots, safe_is_matrix, logical(1), USE.NAMES = FALSE)
  if (any(!valid) && !.skip.invalid) {
    invalid_vars <- (names(dots) %||% seq_along(dots))[!valid]
    cli_abort("the fellowing element{?s} {?is/are} not valid matrix-like object: {.filed {invalid_vars}}")
  }

  if (.skip.invalid) {
    dots <- dots[valid]
  }

  if (length(dots) == 0) {
    out <- structure(
      .Data = list(),
      row_names = NULL,
      col_names = NULL,
      class = "matrix_data"
    )
    return(out)
  }

  ## keep all input is matrix
  dots <- lapply(dots, safe_as_matrix, .keep.type = .keep.type, .quietly = .quietly)
  ## check input
  dots <- check_matrix(dots, .keep = .keep, arg = "...")
  structure(
    .Data = dots,
    row_names = rownames(dots[[1]]),
    col_names = colnames(dots[[1]]),
    class = "matrix_data"
  )
}

#' @method print matrix_data
#' @keywords internal
#' @export
print.matrix_data <- function(x, ...) {
  n <- nrows(x)
  m <- ncols(x)
  rnm <- row_names(x)
  cnm <- col_names(x)

  cli::cli_div(theme = list(span.emph = list(color = "steelblue")))
  cli::cli_text("# A matrix data object[{.emph {n}}, {.emph {m}}]")
  cli::cli_text("Length: {.emph {length(x)}}")
  if (length(x) > 0) {
    cli::cli_text("Names: {.emph {names(x)}}")
  }
  if (!is.null(rnm)) {
    cli::cli_text('Row Names: {.emph {glue::glue_collapse(rnm, ", ", 60)}}')
  }
  if (!is.null(cnm)) {
    cli::cli_text('Column Names: {.emph {glue::glue_collapse(cnm, ", ", 60)}}')
  }
  cli::cli_end()

  invisible(x)
}

#' @title Matrix-like
#' @description `safe_is_matrix` tests if its argumet is a matrix-like object.
#' @param x any `R` object.
#' @param .keep.type only works for `data.frame` elements. Should be one of:
#'   - `[function]`: a predicate function to be applied to the columns.
#'   - `[character]`: if is "any" (default) means that all columns will be preserved.
#'   In other cases, only columns of the specified type are preserved. For example,
#'   `.keep.type = "numeric"` means that only columns of numerical type in the `data.frame`
#'   are preserved.
#'   - `[logical]`: only columns with `TRUE` are preserved.
#' @param quietly logical. If `TRUE`, no message is printed.
#' @param ... not used.
#' @keywords internal
#' @name matrix_like
#' @author Hou Yun
#' @export
#' @examples
#' safe_as_matrix(mtcars)
#'
#' safe_as_matrix(iris)
safe_is_matrix <- function(x, ...) {
  UseMethod("safe_is_matrix")
}

#' @name matrix_like
#' @method safe_is_matrix default
#' @export
safe_is_matrix.default <- function(x, ...) {
  is.matrix(x) || is.data.frame(x) || inherits(x, "dist") || inherits(x, "raster")
}

#' @name matrix_like
#' @keywords internal
#' @export
safe_as_matrix <- function(x, ...) {
  UseMethod("safe_as_matrix")
}

#' @name matrix_like
#' @method safe_as_matrix matrix
#' @export
safe_as_matrix.matrix <- function(x, ...) x

#' @name matrix_like
#' @method safe_as_matrix data.frame
#' @export
safe_as_matrix.data.frame <- function(x,
                                      .keep.type = NULL,
                                      .quietly = FALSE,
                                      ...) {
  check_bool(.quietly)

  if (is.null(.keep.type)) {
    x <- keep_common(x, .quietly = .quietly)
  } else {
    if (is_formula(.keep.type)) as_function(.keep.type)
    if (is.function(.keep.type)) {
      ind <- vapply(x, .keep.type, logical(1), USE.NAMES = FALSE)
      x <- x[ind]
    } else if (is.character(.keep.type)) {
      .keep.type <- arg_match(.keep.type,
        values = c(
          "any", "numeric", "character", "integer",
          "complex", "factor", "POSIXct", "POSIXt"
        ),
        multiple = TRUE
      )
      if (!"any" %in% .keep.type) {
        if ("numeric" %in% .keep.type) {
          .keep.type <- unique(c("integer", .keep.type))
        }
        ind <- vapply(x, function(v) length(intersect(class(v), .keep.type)) >= 1,
          logical(1),
          USE.NAMES = FALSE
        )
        x <- x[ind]
      }
    } else if (is.logical(.keep.type)) {
      x <- x[.keep.type]
    } else {
      cli_abort("{.arg .keep.type} must be an {.cls function}, {.cls character} or {.cls logical} object.")
    }
  }


  as.matrix(x)
}

#' @name matrix_like
#' @method safe_as_matrix dist
#' @export
safe_as_matrix.dist <- function(x, ...) as.matrix(x)

#' @name matrix_like
#' @method safe_as_matrix raster
#' @export
safe_as_matrix.raster <- function(x, ...) as.matrix(x)

#' @name matrix_like
#' @method safe_as_matrix default
#' @export
safe_as_matrix.default <- function(x, ...) {
  cli_abort("Cannot convert {.cls {obj_type_friendly(x)}} object to {.cls matrix}.")
}

#' @noRd
keep_common <- function(x, .quietly = FALSE) {
  if (length(x) == 0) {
    return(x)
  }

  type <- vapply(x, function(.x) class(vec_ptype(.x))[1], character(1),
    USE.NAMES = FALSE
  )
  if (vec_unique_count(type) <= 1) {
    .keep <- vec_rep(TRUE, length(x))
  } else {
    n <- vec_count(type)
    .keep <- type == n$key[1]
    if (!.quietly) {
      cli_warn(c("the following variable{?s} will be removed: {.field {names(x)[!.keep]}}",
        i = "you can set {.arg .keep.type} argument to override this"
      ))
    }
  }
  x[.keep]
}
