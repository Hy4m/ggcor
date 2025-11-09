#' Deprecate
#' @description These functions have been deprecated.
#' @param ... not used.
#' @keywords internal
#' @rdname deprecated
#' @export
fast_correlate <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "fast_correlate()",
    details = "please use `correlate(..., engine = \"WGCNA\")` instead."
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
fast_correlate2 <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "fast_correlate2()",
    details = "please use `correlate(..., engine = \"picante\")` instead."
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
anno_link <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "add_link()",
    details = "please use `geom_couple(...)` instead."
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
as_matrix_data <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "as_matrix_data()",
    details = "please use `matrix_data(...)` instead."
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
as_correlate <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "as_corrlate()"
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
hyplot <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "hyplot()",
    details = "please use `qcorrplot(...)` instead."
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
rand_correlate <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "rand_correlate()"
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
rand_dataset <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "rand_dataset()"
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
geom_doughnut <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "geom_doughnut()"
  )
}


#' @keywords internal
#' @rdname deprecated
#' @export
random_forest <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "random_forest()",
    details = "please use `ft_imp(..., model = \"rf\")` instead."
  )
}

#' @keywords internal
#' @rdname deprecated
#' @export
calc_relimp <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.0.0",
    what = "calc_relimp()",
    details = "please use `ft_imp(..., model = \"glm\")` instead."
  )
}
