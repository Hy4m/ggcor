#' Mantel and partial mantel test for dissimilarity matrices
#' @title Mantel test
#' @param spec,env data frame object.
#' @param env.ctrl NULL (default), TRUE or a data frame.
#' @param mantel.fun string, function of mantel test.
#'   - **"mantel"**: use `vegan::mantel()` (default)
#'   - **"mantel.randtest"**: use `ade4::mantel.randtest()` (fast)
#'   - **"mantel.rtest"**: use `ade4::mantel.rtest()` (slow)
#'   - **"mantel.partial"**: use `vegan::mantel.partial()` (partial mantel test)

#' @param spec.select use for grouping columns.
#'   - **`NULL`** (default): means that all the variables in `spec` are treated
#'   as a column group
#'   - **`list`**: must be a named list and each element is an valid column index
#'   of `spec`.
#'   - **`vector`**: must be a named vector and all names must be in names of `spec`.
#'   Each unique element in the vector means a column group.
#'
#' @param env.select use for grouping columns.
#'   - **`NULL`** (default): means that all the variables in `env` are treated
#'   as a column group
#'   - **`list`**: must be a named list and each element is an valid column index
#'   of `spec`.
#'   - **`vector`**: must be a named vector and all names must be in names of `env`.
#'   Each unique element in the vector means a column group.
#'
#' @param spec.dist dist function using for transform `spec`.
#'   - **`NULL`** (default): pick appropriate distance function automatically
#'   - **`character`**: method of dist, supports all methods in `stats::dist()`
#'   and `vegan::vegdist()`
#'   - **`function`**: usually ccreated by `dist_func()`, but also supports
#'   custom distance functions
#'
#' @param env.dist dist function using for transform `env`.
#'   - **`NULL`** (default): pick appropriate distance function automatically
#'   - **`character`**: method of dist, supports all methods in `stats::dist()`
#'   and `vegan::vegdist()`
#'   - **`function`**: usually ccreated by `dist_func()`, but also supports
#'   custom distance functions
#'
#' @param env.ctrl.dist dist function using for transform `env.ctrl`.
#'   - **`NULL`** (default): pick appropriate distance function automatically
#'   - **`character`**: method of dist, supports all methods in `stats::dist()`
#'   and `vegan::vegdist()`
#'   - **`function`**: usually ccreated by `dist_func()`, but also supports
#'   custom distance function
#'
#' @param seed a integer value for random permutate.
#' @param ... extra params passing to `mantel.fun`.
#' @return a data.frame.
#' @importFrom dplyr mutate
#' @importFrom stats setNames
#' @importFrom purrr pmap pmap_dfr map map_dbl in_parallel
#' @importFrom cli cli_inform
#' @rdname mantel_test
#' @author Hou Yun
#' @export
#' @examples \dontrun{
#' library(vegan)
#' data("varespec")
#' data("varechem")
#'
#' ## set group id of `spec` on columns by `spec.select`
#' mantel_test(varespec, varechem,
#'   spec.select = list(spec01 = 1:5, spec02 = 6:12)
#' )
#'
#' ## set group id of `spec` on columns by `spec.select`
#' ## set group id of `env` on columns by `env.select`
#' mantel_test(varespec, varechem,
#'   spec.select = list(spec01 = 1:5, spec02 = 6:12),
#'   env.select = list(env01 = 1:5, env02 = 6:10, env03 = 11:14)
#' )
#' }
mantel_test <- function(spec,
                        env,
                        env.ctrl = NULL,
                        mantel.fun = "mantel",
                        spec.select = NULL,
                        env.select = NULL,
                        spec.dist = NULL,
                        env.dist = NULL,
                        env.ctrl.dist = NULL,
                        seed = 123,
                        ...) {
  mantel.fun <- arg_match0(
    mantel.fun,
    c("mantel", "mantel.partial", "mantel.randtest", "mantel.rtest")
  )
  if (mantel.fun %in% c("mantel", "mantel.partial")) {
    check_installed("vegan", reason = "for `mantel_test()`")
  } else {
    check_installed("ade4", reason = "for `mantel_test()`")
  }
  .FUN <- switch(mantel.fun,
    "mantel" = vegan::mantel,
    "mantel.partial" = vegan::mantel.partial,
    "mantel.randtest" = ade4::mantel.randtest,
    "mantel.rtest" = ade4::mantel.rtest
  )

  ## check spec.select and env.select
  spec.select <- enquo(spec.select)
  if (quo_is_null(spec.select)) {
    spec.select <- list(spec = names(spec))
  } else {
    spec.select <- selected_vars(
      .data = spec, .select = spec.select, error_arg = "spec.select"
    )
  }

  env.select <- enquo(env.select)
  if (quo_is_null(env.select)) {
    env.select <- as.list(setNames(names(env), names(env)))
  } else {
    env.select <- selected_vars(
      .data = env, .select = env.select, error_arg = "env.select"
    )
  }

  ## check dist method of spec
  ## default dist method of spec is "bray", but
  ## 1. if contains non-numeric vars, use "gowdis"
  ## 2. if any sum of rows is zero, use "euclidean"
  if (is.null(spec.dist)) {
    spec.dist.default <- pick_default_dist(
      map(spec.select, function(ind) spec[ind]),
      default = "bray"
    )
  } else {
    spec.dist.default <- NULL
  }

  spec.dist <- check_dist(
    d = spec.dist,
    error_arg = "spec",
    default = spec.dist.default
  )

  ## check dist method of env
  ## default dist method of env is "euclidean", but
  ## if contains non-numeric vars, use "gowdis"
  if (is.null(env.dist)) {
    env.dist.default <- pick_default_dist(
      map(env.select, function(ind) env[ind]),
      default = "euclidean"
    )
  } else {
    env.dist.default <- NULL
  }

  env.dist <- check_dist(
    d = env.dist,
    error_arg = "env",
    default = env.dist.default
  )

  ## check env.ctrl if mantel.fun = "mantel.partial"
  if (mantel.fun == "mantel.partial") {
    env.ctrl <- check_env_ctrl(env, env.ctrl, env.select)

    ## check dist method of env.ctrl
    ## default dist method of spec is "euclidean", but
    ## if contains non-numeric vars, use "gowdis"
    if (is.null(env.ctrl.dist)) {
      env.ctrl.dist.default <- pick_default_dist(env.ctrl, default = "euclidean")
    } else {
      env.ctrl.dist.default <- NULL
    }

    env.ctrl.dist <- check_dist(
      d = env.ctrl.dist,
      error_arg = "env.ctrl",
      default = env.ctrl.dist.default
    )
  }


  ids <- vec_expand_grid(
    spec = names(spec.select),
    env = names(env.select)
  )
  mod <- purrr::map2(
    ids$spec, ids$env,
    function(s, e) {
      if (mantel.fun == "mantel.partial") {
        withr::with_seed(
          seed = seed,
          .FUN(
            spec.dist(spec[spec.select[[s]]]),
            env.dist(env[env.select[[e]]]),
            env.ctrl.dist(env.ctrl[[e]]),
            ...
          )
        )
      } else {
        withr::with_seed(
          seed = seed,
          .FUN(
            spec.dist(spec[spec.select[[s]]]),
            env.dist(env[env.select[[e]]]),
            ...
          )
        )
      }
    },
    .progress = TRUE
  )

  rp <- extract_mantel(mod)
  structure(
    .Data = data_frame0(
      !!!ids,
      r = rp$r,
      p = rp$p
    ),
    class = c("mantel_tbl", "tbl_df", "tbl", "data.frame")
  )
}

#' @noRd
extract_mantel <- function(x, .f = "mantel") {
  if (.f %in% c("mantel", "mantel.partial")) {
    list(
      r = map_dbl(x, in_parallel(function(.x) .x[["statistic"]])),
      p = map_dbl(x, in_parallel(function(.x) .x[["signif"]]))
    )
  } else {
    list(
      r = map_dbl(x, in_parallel(function(.x) .x[["obs"]])),
      p = map_dbl(x, in_parallel(function(.x) .x[["pvalue"]]))
    )
  }
}



#' @noRd
all.dist.method <- c(
  "manhattan", "euclidean", "canberra", "clark", "bray", "kulczynski",
  "jaccard", "gower", "altGower", "morisita", "horn", "mountford", "raup",
  "binomial", "chao", "cao", "mahalanobis", "chisq", "chord", "hellinger",
  "aitchison", "robust.aitchison", "maximum", "binary", "minkowski"
)

#' @noRd
check_env_ctrl <- function(env, env.ctrl, env.select) {
  if (is.null(env.ctrl)) {
    cli_abort("Did you forget to set the {.arg env.ctrl} argument?")
  }

  env.name <- names(env)
  if (is_true(env.ctrl)) {
    env.ctrl.nm <- map(env.select, function(nm) setdiff(env.name, nm))
    if (any(map_dbl(env.ctrl.nm, length) < 1)) {
      cli_abort("{.arg env.ctrl} is empty.")
    }
    env.ctrl <- map(env.ctrl.nm, function(nm) subset(env, select = nm, drop = FALSE))
  }

  if (!is.data.frame(env.ctrl) && !is.list(env.ctrl)) {
    env.ctrl <- as.data.frame(env.ctrl)
  }

  if (is.data.frame(env.ctrl)) {
    if (nrow(env.ctrl) != nrow(env)) {
      cli_abort("{.arg env.ctrl} must have the same rows as {.arg env}.")
    }
    env.ctrl <- set_names(rep_len(list(env.ctrl), length(env.select)), names(env.select))
  } else {
    ns <- map_dbl(env.ctrl, nrow)
    if (unique(ns) != nrow(env)) {
      cli_abort("each element of {.arg env.ctrl} must have the same rows as {.arg env}")
    }
  }

  if (!all(names(env.select) %in% names(env.ctrl))) {
    cli_abort(c("{.arg env.ctrl} is incompatible with {.arg env.select}",
      i = "the following {.arg env.select} don't have a matched {.arg env.ctrl}",
      i = "{setdiff(names(env.select), names(env.ctrl))}"
    ))
  }

  env.ctrl
}


#' @noRd
check_dist <- function(d, error_arg = "", default = "euclidean") {
  if (is.function(d)) {
    return(d)
  }

  if (is.null(d)) {
    cli_inform("Picking {.emph {default}} dist method for {.arg {error_arg}}.")
    d <- default
  }

  d <- arg_match0(d, all.dist.method)
  if (d == "gower") {
    d <- dist_func(.FUN = "gowdis")
  } else if (d %in% c(
    "manhattan", "euclidean", "canberra",
    "maximum", "binary", "minkowski"
  )) {
    d <- dist_func(.FUN = "dist", method = d)
  } else {
    d <- dist_func(.FUN = "vegdist", method = d)
  }

  d
}

#' @noRd
pick_default_dist <- function(l, default = "bray") {
  all.is.numeric <- all(
    vapply(l, function(x) all(vapply(x, is.numeric, logical(1))), logical(1))
  )
  if (!all.is.numeric && default != "gower") {
    default <- "gower"
  }

  if (default == "bray") {
    any.rowsum.is.zero <- any(
      vapply(l, function(x) any(rowSums(x) == 0), logical(1))
    )

    if (any.rowsum.is.zero) {
      default <- "euclidean"
    }
  }

  default
}

#' @noRd
selected_vars <- function(.data,
                          .select,
                          error_arg = "",
                          error_call = caller_env()) {
  .select <- expr_text(.select)
  .select <- gsub("\n", "", .select)
  pattern <- "^\\s*~?\\s*(\\.|list)\\(\\s*(.*)\\s*,?\\s*\\)\\s*$"
  if (!grepl(pattern, .select)) {
    cli_abort("{.arg {error_arg}} must be a `list(...)`, or it's shortcut `.(...)`",
      call = error_call
    )
  }
  .select <- gsub(pattern, "\\2", .select)
  .select <- unlist(strsplit(.select, ""))
  lhs <- which(.select == "(")
  rhs <- which(.select == ")")
  comma <- which(.select == ",")
  if (length(lhs) != length(rhs)) {
    cli_abort("{.arg {error_arg}} is not a valid select expression",
      call = error_call
    )
  }
  for (ii in seq_along(lhs)) {
    comma <- comma[comma < lhs[ii] | comma > rhs[ii]]
  }
  ## ugly way to parse select expression
  .select[comma] <- "##.+.##"
  .select <- unlist(
    strsplit(paste0(.select, collapse = ""), "##.+.##", fixed = TRUE)
  )
  not_named <- !grepl("=", .select)
  .select[not_named] <- paste0(.select[not_named], "=", .select[not_named])
  pattern <- "^\\s*(.*)\\s*\\=\\s*(.*)\\s*$"
  .select <- setNames(
    trimws(gsub(pattern, "\\2", .select)),
    trimws(gsub(pattern, "\\1", .select))
  )
  .select <- parse_exprs(.select)
  .select <- lapply(.select, function(condition) {
    names(dplyr::select(.data = .data, !!condition))
  })
  .select[vapply(.select, function(v) length(v) > 0, logical(1),
    USE.NAMES = TRUE
  )]
}
