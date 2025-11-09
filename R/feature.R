#' @title Feature Importance
#' @param y,x `data.frame` object.
#' @param formula `formula` object used to  description of the model.
#' @param model one of "rf" (random forest model), "lm" (linear model), "glm"
#' (generalized linear model), "gam" (generalized additive model) and "glmm"
#' (linear mixed-effects model).
#' @param use.hp only works for linear model and generalized linear model, and
#' it means using the `glmm.hp` package to calculate feature importance.
#' @param args a `list` of other parameters passing to the feature importance
#' calculation function.
#' @param ... extra parameters passing to the model function.
#' @return a ft_imp object.
#' @rdname ft_imp
#' @author Hou Yun
#' @export
ft_imp <- function(y,
                   x,
                   formula = NULL,
                   model = "rf",
                   use.hp = FALSE,
                   args = list(),
                   ...) {
  check_data_frame(y)
  check_data_frame(x)
  check_formula(formula, allow_null = TRUE)
  check_bool(use.hp)
  model <- arg_match0(model, c("lm", "glm", "rf", "gam", "glmm"))
  if (model == "rf") {
    check_installed("rfPermute", reason = "for `ft_imp()`", version = "2.5.0")
  } else if (model == "gam") {
    check_installed(c("mgcv", "gam.hp"), reason = "for `ft_imp()`")
  } else if (model == "glmm") {
    check_installed(c("lme4", "lmerTest", "glmm.hp"), reason = "for `ft_imp()`")
  } else {
    if (use.hp) {
      check_installed("glmm.hp", reason = "for `ft_imp()`")
    } else {
      check_installed("relaimpo", reason = "for `ft_imp()`")
    }
  }

  if (is.null(formula)) {
    if (model %in% c("lm", "glm", "rf")) {
      formula <- paste0(". ~", paste0(names(x), collapse = " + "))
    } else if (model == "gam") {
      formula <- paste0(". ~", paste0("s(", names(x), ")", collapse = " + "))
    } else {
      cli_abort("Please supply {.arg .formula} argument")
    }
  }
  formula <- as.formula(formula)
  rhs <- as.character(formula)[length(as.character(formula))]
  if (length(intersect(names(y), names(x))) > 0) {
    cli_abort(c("Contains duplicated variables?: {.field {intersect(names(y), names(x))}}",
      i = "please check {.arg .y} and {.arg .x}) arguments"
    ))
  }

  data <- vec_cbind(y, x, .name_repair = "minimal")
  mod <- purrr::map(
    names(y),
    function(v) {
      .f <- as.formula(paste0(v, " ~ ", rhs))
      .m <- switch(model,
        "rf" = rfPermute::rfPermute(.f, data = data, ...),
        "lm" = stats::lm(.f, data = data, ...),
        "glm" = stats::glm(.f, data = data, ...),
        "glmm" = lme4::lmer(.f, data = data, ...),
        "gam" = mgcv::gam(.f, data = data, ...)
      )
      inject(imp(.m, !!!args))
    },
    .progress = TRUE
  )
  explained <- purrr::map_dbl(mod, "explained")
  importance <- as.matrix(purrr::map_dfr(mod, "importance"))
  pvalue <- as.matrix(purrr::map_dfr(mod, "pvalue"))

  names(explained) <- names(y)
  rownames(importance) <- names(y)
  rownames(pvalue) <- names(y)
  structure(
    .Data = list(
      explained = explained,
      importance = importance,
      pvalue = pvalue
    ), class = "ft_imp"
  )
}

#' @title Calculate Feature Importance
#'
#' @description The function designed to calculate feature importance,
#' and currently supports linear models, generalized linear models, generalized
#' additive models, generalized mixed-effects linear models, and random forest
#' models.
#'
#' @param x model object (`lm`, `glm`, and so on).
#' @param use.hp logical. only works for linear model and generalized linear
#' model, and it means using the `glmm.hp` package to calculate feature importance.
#' @param type see details.
#' @param ... other parameters passing to importance function.
#'
#' @return a list of feature importance.
#'   - `explained`: the proportion of the response variable explained.
#'   - `importance`: the feature importance of explanatory variables.
#'   - `pvalue`: the significance level of explanatory variables.
#'
#' @keywords internal
#' @rdname imp
#' @export
imp <- function(x, ...) {
  UseMethod("imp")
}

#' @rdname imp
#' @method imp lm
#' @export
imp.lm <- function(x,
                   use.hp = FALSE,
                   type = NULL,
                   ...) {
  check_bool(use.hp)
  if (use.hp) {
    type <- type %||% "adjR2"
  } else {
    type <- type %||% "lmg"
  }

  sm <- summary(x)
  pvalue <- extract_col(sm$coefficients, "Pr(>|t|)")
  pvalue <- pvalue[!grepl("Intercept", names(pvalue), ignore.case = TRUE)]
  if (use.hp) {
    impo <- glmm.hp::glmm.hp(x, type = type, ...)
    explained <- unname(impo$r.squaredGLMM[1, 1]) * 100
    importance <- extract_col(impo$hierarchical.partitioning, "Individual")
  } else {
    cr <- relaimpo::calc.relimp(x, ...)
    explained <- extract_s4(cr, "R2") * 100
    importance <- extract_s4(cr, type)
  }
  list(
    explained = explained,
    importance = importance,
    pvalue = pvalue
  )
}

#' @rdname imp
#' @method imp glm
#' @export
imp.glm <- function(x, use.hp = FALSE, type = NULL, ...) {
  NextMethod()
}

#' @rdname imp
#' @method imp rfPermute
#' @export
imp.rfPermute <- function(x, ...) {
  type <- x$rf$type
  impo <- rfPermute::importance(x, scale = TRUE, ...)
  if (type == "classification") {
    explained <- 100 - 100 * x$rf$err.rate[x$rf$ntree, "OOB"]
    importance <- extract_col(impo, "MeanDecreaseAccuracy")
    pvalue <- extract_col(impo, "MeanDecreaseAccuracy.pval")
  } else {
    explained <- 100 * x$rf$rsq[length(x$rf$rsq)]
    importance <- extract_col(impo, "%IncMSE")
    pvalue <- extract_col(impo, "%IncMSE.pval")
  }

  list(
    explained = explained,
    importance = importance,
    pvalue = pvalue
  )
}

#' @rdname imp
#' @method imp lmerMod
#' @export
imp.lmerMod <- function(x, type = "adjR2", ...) {
  sm <- summary(lmerTest::as_lmerModLmerTest(x))
  pvalue <- extract_col(sm$coefficients, "Pr(>|t|)")
  pvalue <- pvalue[!grepl("Intercept", names(pvalue), ignore.case = TRUE)]
  impo <- glmm.hp::glmm.hp(x, type = type, ...)
  explained <- unname(impo$r.squaredGLMM[1, 1]) * 100
  importance <- extract_col(impo$hierarchical.partitioning, "Individual")

  list(
    explained = explained,
    importance = importance,
    pvalue = pvalue
  )
}

#' @rdname imp
#' @method imp gam
#' @export
imp.gam <- function(x, type = "dev", ...) {
  sm <- summary(x)

  pvalue <- NULL
  if (!is.null(sm$p.table)) {
    pvalue <- vec_c(pvalue, extract_col(sm$p.table, "Pr(>|t|)"))
  }
  if (!is.null(sm$s.table)) {
    pvalue <- vec_c(pvalue, extract_col(sm$s.table, "p-value"))
  }

  pvalue <- pvalue[!grepl("Intercept", names(pvalue), ignore.case = TRUE)]
  impo <- gam.hp::gam.hp(x, type = type, ...)
  explained <- impo[[1]] * 100
  importance <- extract_col(impo$hierarchical.partitioning, "Individual")

  list(
    explained = explained,
    importance = importance,
    pvalue = pvalue
  )
}

#' @noRd
extract_s4 <- function(x, e) {
  do.call("@", list(x, e))
}

#' @noRd
extract_col <- function(x, e) {
  if (nrow(x) == 1L) {
    setNames(x[, e, drop = TRUE], rownames(x))
  } else {
    x[, e, drop = TRUE]
  }
}
