#' @title Coerce to a Graph Object
#' @description Functions to coerce a object to graph if possible.
#' @param x any `R` object.
#' @param simplify if TRUE, will return a simplified graph which do not contain
#' loop and multiple edges.
#' @param directed whether or not to create a directed graph.
#' @param ... other parameters.
#' @return  a graph object.
#' @importFrom igraph as.igraph
#' @importFrom tidygraph as_tbl_graph
#' @author Hou Yun
#' @rdname network
#' @export
as.igraph.md_tbl <- function(x,
                             ...,
                             simplify = TRUE,
                             directed = FALSE) {
  rnm <- row_names(x)
  cnm <- col_names(x)
  x <- dplyr::filter(x, ...)

  if (is.null(simplify)) {
    simplify <- FALSE
  }
  if (is.character(simplify)) {
    simplify <- arg_match0(simplify, c("edges", "nodes", "vertices", "all", "none"))
    simplify <- switch(simplify,
      "edges" = TRUE,
      "all" = "all",
      "nodes" = "vertices",
      "vertices" = "vertices",
      "none" = FALSE
    )
  }

  if (isTRUE(simplify) || simplify == "edges" || simplify == "all") {
    x <- trim_duplicate(x)
  }

  g <- igraph::graph_from_data_frame(
    x,
    directed = directed,
    vertices = unique(c(rnm, cnm))
  )

  if (simplify == "all" || simplify == "vertices") {
    nodes <- igraph::V(g)$name
    degree <- igraph::degree(g)
    nodes <- nodes[degree < 1]
    if (length(nodes) > 0) {
      g <- igraph::delete_vertices(g, nodes)
    }
  }

  g
}

#' @rdname network
#' @export
as.igraph.correlate <- function(x,
                                ...,
                                simplify = TRUE,
                                directed = FALSE) {
  as.igraph(
    x = as_md_tbl(x),
    ...,
    simplify = simplify,
    directed = directed
  )
}

#' @rdname network
#' @export
as.igraph.mantel_tbl <- function(x, ...) {
  as.igraph(as_md_tbl(x), ...)
}

#' @rdname network
#' @export
as.igraph.easycorrelation <- function(x, ...) {
  as.igraph(as_md_tbl(x), ...)
}

#' @rdname network
#' @export
as.igraph.rcorr <- function(x, ...) {
  as.igraph(as_md_tbl(x), ...)
}

#' @rdname network
#' @export
as.igraph.corr.test <- function(x, ...) {
  as.igraph(as_md_tbl(x), ...)
}

#' @rdname network
#' @export
as_tbl_graph.cor_md_tbl <- function(x, ...) {
  as_tbl_graph(as.igraph(x, ...))
}

#' @rdname network
#' @export
as_tbl_graph.correlate <- function(x, ...) {
  as_tbl_graph(as.igraph(x, ...))
}

#' @rdname network
#' @export
as_tbl_graph.mantel_tbl <- function(x, ...) {
  as_tbl_graph(as.igraph(x, ...))
}

#' @rdname network
#' @export
as_tbl_graph.easycorrelation <- function(x, ...) {
  as_tbl_graph(as.igraph(x, ...))
}

#' @rdname network
#' @export
as_tbl_graph.rcorr <- function(x, ...) {
  as_tbl_graph(as.igraph(x, ...))
}

#' @rdname network
#' @export
as_tbl_graph.corr.test <- function(x, ...) {
  as_tbl_graph(as.igraph(x, ...))
}
