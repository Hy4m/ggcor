#' @noRd
parse_safe <- getFromNamespace("parse_safe", "ggplot2")

#' @noRd
aes_modify <- function(aes1, aes2) {
  for (nm in setdiff(names(aes2), names(aes1))) {
    aes1[[nm]] <- aes2[[nm]]
  }
  aes1
}

#' @noRd
data_frame0 <- function(...) {
  data_frame(..., .name_repair = "minimal")
}

#' @noRd
aes_vars <- function(mapping, vars) {
  if (vars %in% names(mapping)) {
    as_name(mapping[[vars]])
  } else {
    NULL
  }
}

#' @noRd
`%||%` <- function(a, b) {
  if (is.null(a)) b else a
}

#' @noRd
empty <- function(df) {
  if (inherits(df, "data.frame") || inherits(df, "matrix")) {
    is.null(df) || nrow(df) == 0 || ncol(df) == 0
  } else {
    is.null(df) || length(df) == 0
  }
}

#' @noRd
ggname <- function(prefix, grob) {
  grob$name <- grid::grobName(grob, prefix)
  grob
}

#' @noRd
rename <- function(data, ...) {
  ll <- dots_list(..., .named = TRUE, .homonyms = "last")

  if (length(ll) == 0) {
    data
  } else {
    nm <- names(data)
    old <- unname(unlist(ll))[unname(unlist(ll)) %in% nm]
    new <- names(ll)[unname(unlist(ll)) %in% nm]

    nm[match(old, nm)] <- new
    names(data) <- nm
  }
  data
}

#' @noRd
has_rowname <- function(x) {
  if (!is.matrix(x)) x <- as.matrix(x)

  !is.null(rownames(x)) && all(rownames(x) != "")
}

#' @noRd
has_colname <- function(x) {
  !is.null(colnames(x)) && all(colnames(x) != "")
}

##' @noRd
find <- function(what, dir = getwd(), ...) {
  oldwd <- getwd()
  on.exit(setwd(oldwd))

  setwd(dir)
  files <- dir()
  if (length(files) < 1) {
    return(NULL)
  }

  was_find <- NULL
  line_num <- list()
  for (f in files) {
    lines <- readLines(f)
    contain <- grepl(what, lines, ...)
    was_find <- c(was_find, any(contain))
    line_num <- c(line_num, list(which(contain)))
  }

  data_frame0(
    dir = dir,
    files = files,
    was_find = was_find,
    line_num = line_num
  )
}

#' @noRd
empty_graph <- function(g) {
  if (!igraph::is.igraph(g)) {
    g <- igraph::as.igraph(g)
  }
  igraph::vcount(g) < 1
}
