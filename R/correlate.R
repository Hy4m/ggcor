#' @title Correlate
#'
#' @description Matrix of Correlations, P-values and confidence intervals

#' @param x a `data.frame` object.
#' @param y a `data.frame` object or `NULL`.
#'
#' @param method a character string indicating which correlation coefficient
#' is to be used.
#'   - **for `engine = "default"`**: should be one of "pearson" (default),
#'   "spearman" or "kendall". This argument has the same effect as the `method`
#'   argument in the `stats::cor()` function.
#'   - **for `engine = "Hmisc"`**: should be one of "pearson" (default) or
#'   "spearman". This argument has the same effect as the `method`
#'   argument in the `Hmisc::rcorr()` function.
#'   - **for `engine = "psych"`**: should be one of "pearson" (default), "spearman"
#'   or "kendall". This argument has the same effect as the `method`
#'   argument in the `psych::corr.test` function.
#'   - **for `engine = "picante"`**: should be one of "pearson" (default) or
#'   "spearman". This argument has the same effect as the `cor.method`
#'   argument in the `picante::cor.table` function.
#'   - **for `engine = "WGCNA"`**: should be one of "pearson" (default),
#'   "spearman" or "kendall". This argument has the same effect as the `method`
#'   argument in the `stats::cor()` function.
#'
#' @param use determines handling of missing data. See `?stats::cor` for details.
#' @param engine one of:
#'   - **"default"**: using internal function (`.correlate()`, not export) to
#'   calculate correlation. At the bottom level, the correlation matrix is
#'   calculated using the `stats::cor()` function, and test for each variable
#'   combination using `stats::cor.test()`. Therefore, this function runs slowly
#'   and should be used with caution when there are more than 200 variables.
#'   - **"Hmisc"** (fast): using `Hmisc::rcorr()` to calculate correlation.
#'   - **"psych"** (slow): using `psych::corr.test` to calculate correlation.
#'   - **"picante"** (fast): using `psych::corr.test` to calculate correlation.
#'   - **"WGCNA"** (fast): using `WGCNA::corAndPvalue` to calculate correlation.
#'
#' @param arg_x,arg_y,call used for print error messages.
#'
#' @param ... extra arguments passing to calculate function.
#' @return a list with correlation matrix, P values matrix, confidence intervals matrix.
#' @importFrom stats cor cor.test p.adjust p.adjust.methods
#' @importFrom cli cli_abort cli_warn
#' @rdname correlate
#' @examples
#' correlate(mtcars)
#'
#' m1 <- as.data.frame(matrix(rnorm(100), nrow = 10))
#' m2 <- as.data.frame(matrix(rnorm(60), nrow = 10))
#' correlate(m1, m2)
#'
#' ## adjust p value
#' correlate(m1, m2)
#'
#' ## other package engine
#' \dontrun{
#' ## use psych engine
#' correlate(m1, engine = "psych")
#'
#' ## use Hmisc engine
#' correlate(m1, engine = "Hmisc")
#'
#' ## use WGCNA engine
#' correlate(m1, m2, engine = "WGCNA")
#'
#' ## use picante engine
#' correlate(m1, engine = "picante")
#' }
#' @seealso \code{\link[stats]{cor}}, \code{\link[stats]{cor.test}}.
#' @author Hou Yun
#' @export
correlate <- function(x,
                      y = NULL,
                      method = "pearson",
                      use = "everything",
                      engine = "default",
                      arg_x = caller_arg(x),
                      arg_y = caller_arg(y),
                      call = caller_env(),
                      ...) {
  check_data_frame(x)
  check_data_frame(y, allow_null = TRUE)
  engine <- arg_match0(engine, c("default", "WGCNA", "picante", "Hmisc", "psych"))

  ## check if y equals to x
  if (identical(x, y)) {
    y <- NULL
  }

  ## remove non-numeric vars carefully
  x_is_num <- vapply(x, is.numeric, logical(1))
  if (!all(x_is_num)) {
    msg <- paste(
      "{sum(!x_is_num)} non-numeric var{?s} in {.arg {arg_x}}",
      "ha{?s/ve} been removed: {.field {names(x)[!x_is_num]}}"
    )
    cli_warn(msg)
    x <- x[x_is_num]
  }

  if (!is.null(y)) {
    y_is_num <- vapply(y, is.numeric, logical(1))
    if (!all(y_is_num)) {
      msg <- paste(
        "{sum(!y_is_num)} non-numeric var{?s} in {.arg {arg_y}}",
        "ha{?s/ve} been removed: {.field {names(y)[!y_is_num]}}"
      )
      cli_warn(msg)
    }

    y <- y[y_is_num]
  }

  ## need check nrow/ncol of x and y
  if (empty(x)) {
    cli_abort("{.arg {arg_x}} is empty.")
  }
  if (!is.null(y)) {
    if (nrow(y) != nrow(x)) {
      cli_abort(
        c("{.arg {arg_y}} must be same rows as {.arg {arg_y}},",
          i = "{.arg {arg_x}} has {nrow(x)} row{?s},",
          i = "{.arg {arg_y}} has {nrow(y)} row{?s}"
        ),
        call = call
      )
    }
  }

  if (engine == "default") {
    out <- .correlate(
      x = x,
      y = y,
      method = method,
      use = use,
      ...
    )
  } else if (engine == "WGCNA") {
    check_installed("WGCNA", reason = "for `correlate()`")
    corr <- WGCNA::corAndPvalue(
      x = x,
      y = y,
      method = method,
      use = use,
      ...
    )
    out <- new_correlate(r = corr$cor, p = corr$p)
  } else if (engine == "picante") {
    check_installed("picante", reason = "for `correlate()`")

    x <- .expand_data(x, y)
    corr <- picante::cor.table(x = x, cor.method = method, ...)
    out <- new_correlate(r = .restore_data(corr$r), p = .restore_data(corr$P))
  } else if (engine == "Hmisc") {
    check_installed("Hmisc", reason = "for `correlate()`")

    x <- .expand_data(x, y)
    corr <- Hmisc::rcorr(
      x = as.matrix(x),
      y = as.matrix(y),
      type = method,
      ...
    )

    diag(corr$P) <- 0
    out <- new_correlate(r = .restore_data(corr$r), p = .restore_data(corr$P))
  } else {
    check_installed("psych", reason = "for `correlate()`")
    corr <- psych::corr.test(
      x = x,
      y = y,
      use = if (use == "everything") "complete" else "pairwise",
      method = method,
      ...
    )
    out <- new_correlate(r = corr$r, p = corr$p)
  }

  out
}

#' @noRd
.correlate <- function(x,
                       y = NULL,
                       method = "pearson",
                       use = "everything",
                       ...) {
  y_is_null <- is.null(y) || identical(x, y)
  y <- y %||% x

  r <- cor(x, if (!y_is_null) y, use = use, method = method)
  p <- matrix(NA, nrow = nrow(r), ncol = ncol(r), dimnames = dimnames(r))

  if (y_is_null) diag(p) <- 0
  purrr::pwalk(
    vec_expand_grid(
      ii = seq_along(x),
      jj = seq_along(y)
    ),
    function(ii, jj) {
      if (y_is_null) {
        if (ii > jj) {
          pvalue <- suppressWarnings(
            cor.test(
              x = x[, ii],
              y = y[, jj],
              method = method,
              ...
            )
          )
          p[ii, jj] <<- p[jj, ii] <<- pvalue$p.value
        }
      } else {
        pvalue <- suppressWarnings(cor.test(
          x = x[, ii],
          y = y[, jj],
          method = method,
          ...
        ))
        p[ii, jj] <<- pvalue$p.value
      }
    },
    .progress = TRUE
  )

  new_correlate(r = r, p = p)
}

#' Print correlate object.
#' @param all if FALSE (default) just print correlation matrix, else will
#'     print all values.
#' @param digits integer indicating the number of decimal places.
#' @param ... extra parameters passing to \code{print}.
#' @method print correlate
#' @rdname correlate
#' @examples
#' m <- correlate(mtcars, cor.test = TRUE)
#' print(m)
#' print(m, TRUE)
#' @export
print.correlate <- function(x, all = FALSE, digits = 3, ...) {
  x <- lapply(x, function(e) {
    if (is.numeric(e) && !is.integer(e)) {
      round(e, digits = digits)
    } else {
      e
    }
  })

  if (all) print(x, ...) else print(x$r, ...)

  invisible(x)
}


#' Init correlate object
#' @description Internal function used to initialize `correlate` object.
#' @param r a correlation matrix.
#' @param p a p value matrix. If NULL means there is no p value.
#'
#' @return a correlate object.
#' @author Hou Yun
#' @keywords internal
#' @export
new_correlate <- function(r, p = NULL) {
  if (!is.matrix(r)) {
    r <- as.matrix(r)
  }
  if (!is.null(p) && !is.matrix(p)) {
    p <- as.matrix(p)
  }
  out <- structure(
    .Data = list(
      r = r,
      p = p
    ),
    class = "correlate"
  )

  check_correlate(out)
}

#' @noRd
.expand_data <- function(x, y = NULL) {
  ## if y is null, is OK
  if (is.null(y)) {
    return(x)
  }

  names(x) <- paste0("__x__", names(x))
  names(y) <- paste0("__y__", names(y))
  vec_cbind(x, y)
}

#' @noRd
.restore_data <- function(x) {
  rnms <- rownames(x)
  cnms <- colnames(x)
  if (nrow(x) == 0 || ncol(x) == 0 ||
    !all(grepl("^(__x__)|(__y__)", rnms)) ||
    !all(grepl("^(__x__)|(__y__)", cnms))) {
    return(x)
  }


  row_ids <- grepl("^__x__", rnms)
  col_ids <- grepl("^__y__", cnms)
  x <- x[row_ids, col_ids, drop = FALSE]
  dimnames(x) <- list(
    gsub("^__x__", "", rnms[row_ids]),
    gsub("^__y__", "", cnms[col_ids])
  )
  x
}
