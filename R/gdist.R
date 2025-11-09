#' @title Distance Matrix Computation
#' @description This function can computes and returns the distance matrix
#' based on the data type.
#' @param .data a data frame object.
#' @param .FUN the name of dist function.
#' @param .formula lambda function used to transform `.data`.
#' @param ... other parameters passing to dist function.
#' @return dist matrix.
#' @rdname gdist
#' @author Hou Yun
#' @export
#' @examples
#' gdist(mtcars)
#' gdist(iris)
#'
#' m <- matrix(sample(LETTERS, 100, TRUE), nrow = 10)
#' gdist(m)
gdist <- function(.data,
                  .FUN = NULL,
                  .formula = NULL,
                  ...) {
  if (!is.data.frame(.data)) {
    .data <- as.data.frame(.data)
  }
  if (nrow(.data) < 1 || ncol(.data) < 1) {
    cli_abort(c("The input data is empty:",
      i = "Number of row{?s}: {nrow(.data)}",
      i = "Number of column{?s}: {ncol(.data)}"
    ))
  }

  for (nm in names(.data)) {
    if (!is.numeric(.data[[nm]]) && !is.factor(.data[[nm]])) {
      .data[[nm]] <- as.factor(.data[[nm]])
    }
  }

  any_factor <- any(vapply(.data, is.factor, logical(1)))

  if (any_factor) {
    if (is.null(.FUN)) .FUN <- "gowdis"
    if (.FUN != "gowdis") {
      cli::cli_warn(c("The data contains factors,",
        i = "`.FUN = {.FUN}` may cause an error",
        i = "I recommend setting: `.FUN = \"gowdis\"`"
      ))
    }
  } else {
    if (is.null(.FUN)) .FUN <- "dist"
  }

  if (identical(.FUN, "vegdist")) {
    check_installed("vegan", reason = "for `gdist()`")
  } else if (identical(.FUN, "gowdis")) {
    check_installed("FD", reason = "for `gdist()`")
  }

  .FUN <- switch(.FUN,
    "dist" = stats::dist,
    "vegdist" = vegan::vegdist,
    "gowdis" = FD::gowdis,
    match.fun(.FUN)
  )

  if (!is.null(.formula)) {
    trans <- as_function(.formula)
    .data <- trans(.data)
  }
  .FUN(.data, ...)
}

#' @rdname gdist
#' @export
dist_func <- function(...) {
  dots <- list2(...)
  function(.data) {
    inject(gdist(.data = .data, !!!dots))
  }
}
