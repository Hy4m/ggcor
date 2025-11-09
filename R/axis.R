#' @title Axis helper function
#' @description functions to add secondary and nested axis.
#' @param key character of secondry axis label.
#' @param ... other parameters passing to `legendry::guide_axis_base`.
#' @param position_aes one of "x" or "y".
#' @return a guide object.
#' @rdname axis
#' @author Hou Yun
#' @export
#' @examples \dontrun{
#' as_md_tbl(mtcars) |>
#'   qcorrplot() +
#'   geom_point() +
#'   secondary_x_axis()
#' }
secondary_x_axis <- function(key = NULL, ...) {
  set_secondary_axis(key = key, ..., position_aes = "x")
}

#' @rdname axis
#' @export
secondary_y_axis <- function(key = NULL, ...) {
  set_secondary_axis(key = key, ..., position_aes = "y")
}

#' @rdname axis
#' @export
set_secondary_axis <- function(key = NULL, ..., position_aes = "x") {
  check_installed("legendry", reason = "for `set_secondary_axis()`")
  position_aes <- arg_match0(position_aes, c("x", "y"))
  structure(
    list2(
      key = key,
      position_aes = position_aes,
      ...
    ),
    class = "SecondaryAxis"
  )
}

#' @export
S7::method(
  update_ggplot,
  list(S7::new_S3_class("SecondaryAxis"), class_ggplot)
) <- function(object, plot, ...) {
  if (!is_qcorrplot(plot)) {
    cli_abort("`set_secondary_axis()` only works for {.cls qcorrplot} object")
  }
  md <- plot@data
  type <- attr(md, "type")
  position_aes <- object$position_aes
  object <- object[setdiff(names(object), "position_aes")]
  if (position_aes == "x") {
    if (!is.null(object$key) && is.vector(object$key)) {
      scale <- plot@scales$get_scales("x")
      key <- legendry::key_minor()(scale)
      if (is_named(object$key)) {
        key$.label <- object$key[key$.value]
        key$.label <- ifelse(is.na(key$.label), "", key$.label)
      } else {
        if (!length(object$key) %in% c(1, nrow(key))) {
          cli_abort("`key` must be length one or length {nrow(key)}")
        }
        key$.label <- object$key
      }
      object$key <- key
    }

    object$position <- switch(type,
      full = "top",
      upper = "bottom",
      lower = "top"
    )

    object <- guides(
      x.sec = do.call(legendry::guide_axis_base, object)
    )
  } else {
    if (!is.null(object$key) && is.vector(object$key)) {
      scale <- plot@scales$get_scales("y")
      key <- legendry::key_minor()(scale)
      if (is_named(object$key)) {
        key$.label <- object$key[key$.value]
        key$.label <- ifelse(is.na(key$.label), "", key$.label)
      } else {
        if (!length(object$key) %in% c(1, nrow(key))) {
          cli_abort("`key` must be length one or length {nrow(key)}")
        }
        key$.label <- object$key
      }
      object$key <- key
    }

    object$position <- switch(type,
      full = "right",
      upper = "left",
      lower = "right"
    )

    object <- guides(
      y.sec = do.call(legendry::guide_axis_base, object)
    )
  }

  plot + object
}
