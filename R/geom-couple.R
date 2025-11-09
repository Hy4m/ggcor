#' @title Link Layer
#' @description  Function to draw mantel test plot on a correlation matrix heatmap.
#' @param data a data frame.
#' @param mapping aesthetic mappings parameters.
#' @param geom "bezier" or "curve".
#' @param drop logical. If TRUE (default), the unused levels will be droped.
#' @param label.size,label.colour,label.family,label.fontface attributes for label.
#' @param nudge_x horizonal justification of label.
#' @param offset.x,offset.y NULL or named-list, add a little offset to the node points.
#' @param ... extra parameters passing to layer function.
#' @return a ggplot layer.
#' @importFrom utils modifyList
#' @rdname geom_couple
#' @author Hou Yun
#' @export
geom_couple <- function(mapping = aes(),
                        data = NULL,
                        geom = "curve",
                        drop = TRUE,
                        label.size = 3.88,
                        label.colour = "black",
                        label.family = "",
                        label.fontface = 1,
                        nudge_x = NULL,
                        offset.x = NULL,
                        offset.y = NULL,
                        ...) {
  geom <- arg_match0(geom, c("bezier", "curve"))
  geom <- switch(geom,
    "bezier" = "geom_bezier",
    "curve" = "geom_curve2"
  )
  check_bool(drop)
  structure(
    .Data = list2(
      mapping = mapping,
      data = data,
      geom = geom,
      drop = drop,
      label.size = label.size,
      label.colour = label.colour,
      label.family = label.family,
      label.fontface = label.fontface,
      nudge_x = nudge_x,
      offset.x = offset.x,
      offset.y = offset.y,
      params = list2(...)
    ),
    class = "GeomCouple"
  )
}

#' @export
S7::method(
  update_ggplot,
  list(S7::new_S3_class("GeomCouple"), class_ggplot)
) <- function(object, plot, ...) {
  data <- get_links(plot = plot, object = object)
  if (empty(data)) {
    return(plot)
  }

  label <- data[vec_unique_loc(data$.from), , drop = FALSE]

  ## mapping of curves
  mapping <- aes(
    x = !!sym(".x"),
    y = !!sym(".y"),
    xend = !!sym(".xend"),
    yend = !!sym(".yend")
  )
  mapping <- aes_modify(mapping, object$mapping)

  ## mapping of labels
  mapping2 <- aes(hjust = !!sym(".hjust"), label = !!sym(".from"))
  mapping2 <- aes_modify(mapping2, mapping)
  mapping2 <- mapping2[intersect(names(mapping2), c("x", "y", "label", "hjust", "vjust"))]

  ## set params
  params <- object$params
  params <- modifyList(params, list(
    data = data,
    mapping = mapping,
    drop = object$drop,
    inherit.aes = FALSE
  ))
  obj <- list(
    do.call(object$geom, params),
    do.call(
      geom_text,
      list(
        mapping = mapping2, data = label,
        size = object$label.size, colour = object$label.colour,
        family = object$label.family, fontface = object$label.fontface,
        nudge_x = object$nudge_x %||% attr(data, "nudge_x") %||% 0,
        nudge_y = object$nudge_y %||% 0, inherit.aes = FALSE
      )
    )
  )

  plot <- plot + obj
  if (!is.null(attr(data, "expand_x"))) {
    plot <- plot + expand_limits(x = attr(data, "expand_x"))
  }

  plot
}


#' @noRd
get_links <- function(plot, object = NULL) {
  if (empty(object$data) || length(plot@layers) == 0) {
    return(NULL)
  }
  ## check if is valid qcorrplot
  ## if not y-axis of plot must be discrete

  pb <- suppressMessages(ggplot_build(plot))
  flipped <- inherits(pb@layout$coord, "CoordFlip")
  xs <- pb@layout$panel_scales_x[[1]]
  ys <- pb@layout$panel_scales_y[[1]]

  if (flipped) {
    if (!inherits(xs, "ScaleDiscretePosition")) {
      cli_abort("{.fn geom_couple} only works for discrete y-axis.")
    }
  } else {
    if (!inherits(ys, "ScaleDiscretePosition")) {
      cli_abort("{.fn geom_couple} only works for discrete y-axis.")
    }
  }

  is.qcorr <- FALSE
  type <- "full"
  diag <- TRUE

  if (is_qcorrplot(plot)) {
    if (identical(col_names(plot@data), xs$get_limits()) &&
      identical(rev(row_names(plot@data)), ys$get_limits())) {
      is.qcorr <- TRUE
    }
  }

  if (is.qcorr) {
    type <- attr(plot@data, "type")
    diag <- attr(plot@data, "diag")

    if (flipped) {
      type <- switch(attr(plot@data, "type"),
        "upper" = "lower",
        "lower" = "upper",
        "full"
      )
    }
  } else {
    type <- "full"
    diag <- TRUE
  }

  xrng <- pb@layout$panel_params[[1]]$x.range
  yrng <- pb@layout$panel_params[[1]]$y.range
  xlim <- pb@layout$panel_params[[1]]$x$limits
  ylim <- pb@layout$panel_params[[1]]$y$limits

  data <- object$data
  data$.hjust <- if (type == "upper") 1 else 0

  ## extract from and to
  from <- object$mapping$from
  to <- object$mapping$to
  from <- if (is.null(from)) data[[1]] else eval_tidy(from, data)
  to <- if (is.null(to)) data[[2]] else eval_tidy(to, data)
  if (is.factor(from)) {
    flvls <- levels(from)
    from <- as.character(from)
    if (object$drop) {
      flvls <- flvls[flvls %in% from]
    }
  } else {
    from <- as.character(from)
    flvls <- unique(from[!is.na(from)])
  }
  if (!is.character(to)) {
    to <- as.character(to)
  }

  if (!any(to %in% ylim) && all(from %in% ylim)) {
    cli_abort("Are you setting the wrong positions for `from` and `to`?")
  }

  n <- length(ylim)
  m <- length(unique(from))
  if (type == "full") {
    l <- diff(xrng)
    x <- rep(xrng[2] + diff(xrng) * 0.4, m)
    y <- seq(n + 0.5, 0.5, length.out = m + 2)[-c(1, m + 2)]
    xend <- rep_len(xrng[2] + diff(xrng) * 0.02, n)
    yend <- 1:n
  } else {
    if (type == "upper") {
      if (m == 1) {
        x <- 0.5 + 0.18 * n
        y <- 0.5 + 0.3 * n
      } else if (m == 2) {
        x <- c(0.5 - 0.02 * n, 0.5 + 0.2 * n)
        y <- c(0.5 + 0.46 * n, 0.5 + 0.2 * n)
      } else {
        y <- seq(0.5 + n * (1 - 0.3), 0.5 + n * 0.1, length.out = m)
        x <- seq(0.5 - 0.25 * n, 0.5 + 0.3 * n, length.out = m)
      }
    } else {
      if (m == 1) {
        x <- 0.5 + 0.82 * n
        y <- 0.5 + 0.7 * n
      } else if (m == 2) {
        x <- c(0.5 + 0.8 * n, 0.5 + 1.02 * n)
        y <- c(0.5 + 0.8 * n, 0.5 + 0.54 * n)
      } else {
        y <- seq(0.5 + n * (1 - 0.1), 0.5 + n * 0.3, length.out = m)
        x <- seq(0.5 + 0.75 * n, 0.5 + 1.3 * n, length.out = m)
      }
    }
    xend <- n:1
    yend <- 1:n
    if (type == "upper") {
      if (isTRUE(diag)) {
        xend <- xend - 1
      }
    } else {
      if (isTRUE(diag)) {
        xend <- xend + 1
      }
    }
  }

  x <- set_names(x, flvls)
  y <- set_names(y, flvls)
  xend <- set_names(xend, ylim)
  yend <- set_names(yend, ylim)

  if (!is.null(object$offset.x)) {
    offset.x <- as.list(object$offset.x)
    x <- inject(offset(`_x` = x, !!!offset.x))
    xend <- inject(offset(`_x` = xend, !!!offset.x))
  }
  if (!is.null(object$offset.y)) {
    offset.y <- as.list(object$offset.y)
    y <- inject(offset(`_x` = y, !!!offset.y))
    yend <- inject(offset(`_x` = yend, !!!offset.y))
  }

  data <- data_frame0(data,
    .from = from, .to = to, .x = x[from],
    .y = y[from], .xend = xend[to], .yend = yend[to]
  )
  attr(data, "nudge_x") <- if (type == "upper") -0.02 * diff(xrng) else 0.02 * diff(xrng)
  if (type %in% c("full", "lower")) {
    attr(data, "expand_x") <- 0.1 * diff(range(data$.x, xrng, na.rm = TRUE)) +
      max(data$.x, xrng, na.rm = TRUE)
  } else {
    attr(data, "expand_x") <- -0.1 * diff(range(data$.x, xrng, na.rm = TRUE)) +
      min(data$.x, xrng, na.rm = TRUE)
  }

  data
}

#' @noRd
offset <- function(`_x`, ...) {
  ## use ugly mode argument name (`_x`) to avoid conflict
  dots <- dots_list(..., .homonyms = "last", .ignore_empty = "all")
  if (length(`_x`) == 0 || length(dots) == 0 || !is_named(`_x`) ||
    !is_named(dots) || length(intersect(names(`_x`), names(dots))) == 0) {
    return(`_x`)
  }

  modifier <- intersect(names(`_x`), names(dots))
  dots <- dots[modifier]

  one_length_num <- vapply(dots, length, numeric(1)) == 1L &
    vapply(dots, is.numeric, logical(1))
  if (!all(one_length_num)) {
    cli_abort(c("{.arg offset_*} should be an named and one-length numeric vector",
      x = "but the following elements is not: {.field {names(dots)[!one_length_num]}}"
    ))
  }

  if (is.list(`_x`)) {
    for (m in modifier) {
      idx <- which(names(`_x`) == m)
      for (ii in idx) {
        `_x`[[ii]] <- `_x`[[ii]] + dots[[m]]
      }
    }
  } else {
    for (m in modifier) {
      idx <- which(names(`_x`) == m)
      `_x`[idx] <- `_x`[idx] + dots[[m]]
    }
  }

  `_x`
}
