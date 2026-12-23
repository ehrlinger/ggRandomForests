##=============================================================================
#' Individual (local) variable importance from a varPro fit
#'
#' Tidy wrapper around [varPro::ivarpro()] for regression, classification
#' and survival fits. Each value is a local slope: how the forest's
#' prediction for one observation changes as one variable changes. Returns
#' one row per (observation, variable) pair where the local-importance cell
#' is non-NA; classification adds a `class` column. `which_obs` collapses to a per-observation
#' profile; `which_class` collapses to a single class. Optional
#' `ivarpro_fit` argument lets callers cache the expensive
#' `ivarpro()` call.
#'
#' @section What this is doing:
#' `ivarpro()` explains the forest's own out-of-bag predictions, one
#' observation at a time. Its scores are local slopes (Lu and Ishwaran call
#' them gradients): how the prediction changes as one predictor changes, near
#' that observation. They are not the release-rule contrasts that
#' [gg_varpro()] summarizes, although they are computed on the same rules.
#'
#' Each forest rule marks out a region. To study one predictor, `ivarpro()`
#' drops the rule's restrictions on that predictor and keeps the others, which
#' adds observations to the comparison group. For a continuous predictor it
#' then fits a straight line to the predictions of the observations near the
#' rule's center and keeps the slope. For a 0/1 predictor the slope is the
#' difference in mean prediction between the two levels. With
#' `use.loo = TRUE` (the default), leave-one-out prediction error chooses how
#' wide that neighborhood is. Each rule's slope goes to the rule's
#' out-of-bag members, and an observation's score is the average over the
#' rules that apply to it.
#'
#' No permutation and no synthetic data: every slope is fitted to observed
#' rows. This is the property that separates the varPro family from the
#' permutation (or anti-split) importance that [gg_vimp()] reports.
#'
#' @section What `local_imp` actually is (pedantic):
#' `local_imp[i, v]` is the **average local slope** of the prediction in
#' variable `v` for observation `i`, NOT a permutation importance and NOT a
#' SHAP value: a row's scores do not add up to its prediction. **Sign carries
#' direction**: positive means the prediction rises with `v` near observation
#' `i`, negative means it falls. **Magnitude depends on `scale`**.
#' `scale = "local"` (the default) multiplies the slope by the predictor's
#' spread in the neighborhood, and `scale = "global"` by its standard
#' deviation over the training data; both are in the units of the prediction.
#' `scale = "none"` leaves the slope per unit of the predictor, so variables
#' in different units cannot be ranked against each other. `use.abs = TRUE`
#' averages absolute slopes and discards the direction.
#'
#' The matrix is **heavily sparse**: an observation is scored only by rules
#' that hold it out-of-bag, and only where there are enough observations to
#' fit a slope. On real data, per-variable NA fractions of 50-95% are common.
#' Comparison with `gg_varpro()` (aggregate split-strength) and
#' `gg_beta_varpro()` (per-rule lasso beta) is diagnostic: a variable
#' that's important globally but has a flat slope for a specific case is
#' interesting; the inverse (steep locally but unimportant globally) flags a
#' regime-specific signal.
#'
#' @section Survival:
#' For a survival fit the prediction is the forest's ensemble mortality, a
#' relative-risk score and not a probability. A positive `local_imp` means
#' predicted mortality rises with the variable near that observation, so
#' higher is worse. The output has the same columns as a regression fit.
#' This holds for a `varpro()` fit with a single `rmst` horizon too: it is
#' still a survival fit, and the scores explain mortality, not RMST.
#' A `varpro()` fit to several RMST horizons is multivariate regression
#' (`regr+`), which this wrapper does not support.
#'
#' @section What's in the output:
#' Long-format tidy frame. Regression and survival have columns `obs`,
#' `variable`, `local_imp`, `selected`. Classification adds a `class` column
#' (factor in response-level order). `variable` is a factor whose
#' levels run in ascending `mean(|local_imp|)` across all rows, so the
#' most important variable is the last level and plots at the top;
#' for classification that aggregate is across all (obs, class) so
#' every facet / panel shows variables in the same row order. NA
#' cells are filtered out; the source matrix is sparse, and the
#' tidy frame only carries the cells where local importance is
#' defined.
#'
#' A factor predictor with more than two levels has one `variable` per level,
#' named as `varpro()` encodes it: factor `g` with levels `a`, `b` and `c`
#' appears as `ga`, `gb` and `gc`. The slope for `ga` is the difference in
#' mean prediction between observations at level `a` and those at other
#' levels. A two-level factor keeps its own name. To rename these rows in
#' the plot, give [plot.gg_ivarpro()] labels for the encoded names.
#'
#' Provenance attribute carries `source`, `family`, `ntree`, `cutoff`
#' (named numeric vector: length 1 named `"regr"` for regression or
#' `"surv"` for survival, length K named with class levels for classification),
#' `cutoff_default`, `use.loo`, `scale`, `n_train`, `n_obs`, `n_var`,
#' `precomputed`, `xvar.names`, `class_levels` (classification only),
#' `which_obs`, `which_class`.
#'
#' @section What you use this for:
#' Per-observation interpretation ("which variables drive *this*
#' prediction?"), variable-selection diagnostics via the aggregate
#' distribution view, and side-by-side comparison against
#' [gg_varpro()] / [gg_beta_varpro()] to spot variables that matter
#' locally but not globally (or vice versa).
#'
#' @section Caching:
#' `ivarpro()` is **the most expensive call in varPro** (a neighborhood
#' search for every rule, often minutes on real data).
#' Compute it once and reuse:
#'
#' ```r
#' v   <- varPro::varpro(medv ~ ., data = Boston, ntree = 200)
#' iv  <- varPro::ivarpro(v, scale = "local")              # expensive, once
#' gg_aggregate <- gg_ivarpro(v, ivarpro_fit = iv)          # cheap
#' gg_case1     <- gg_ivarpro(v, ivarpro_fit = iv, which_obs = 1L)
#' ```
#'
#' Provenance carries `precomputed = TRUE` when `ivarpro_fit` was supplied.
#'
#' @section Classification:
#' For a classification fit, `ivarpro()` returns a list of K matrices
#' (one per class) for multi-class, or a flat data.frame for binary.
#' The binary frame explains one class, named by its `target`
#' attribute and by default the first factor level. Because the two
#' class probabilities sum to one, the wrapper derives the other class
#' exactly, as the negated local slopes (or the same values under
#' `use.abs = TRUE`), so both levels are available. A `y.external`
#' profile is not a class probability and is not mirrored: it is kept
#' as a single class, under its target's name when that is a level and
#' under the last level otherwise. The wrapper
#' stacks per-class frames into a long-format frame with a `class`
#' column. `which_class = NULL` returns all classes (binary defaults
#' to the last factor level, the positive-class convention used by
#' `glm` and `gg_roc`); `which_class = "<name>"` filters to a single
#' class. `cutoff` polymorphism mirrors [gg_beta_varpro()]: `NULL`
#' is per-class mean(|local_imp|), a scalar broadcasts, a named
#' numeric vector overrides per class with fallback to that class's
#' mean.
#'
#' @section Reproducibility:
#' Byte-for-byte agreement between cached (`ivarpro_fit = iv`) and
#' uncached (`ivarpro_fit = NULL`) outputs requires reusing the same
#' `ivarpro()` result. `set.seed()` alone is not sufficient because
#' per-rule LOO subsampling can drift across separate calls. Reuse
#' `ivarpro_fit` when reproducibility matters.
#'
#' @note Multivariate regression (`regr+`) fits are not supported. The
#'   unsupported-family path reports the family it received.
#'
#' @param object A `varpro` fit from [varPro::varpro()] (regression,
#'   classification or survival family).
#' @param ... Forwarded to [varPro::ivarpro()] when `ivarpro_fit = NULL`;
#'   ignored otherwise (with a warning). Documented forwardables:
#'   `adaptive`, `cut`, `cut.max`, `ncut`, `nmin`, `nmax`, `noise.na`,
#'   `max.rules.tree`, `max.tree`, `use.loo`, `use.abs`, `scale`.
#' @param which_obs Optional integer scalar; 1-based row index into the
#'   training data. `NULL` (default) returns the aggregate view.
#' @param which_class Optional response level name. `NULL` default on a
#'   binary classification fit resolves to the last factor level
#'   (positive-class convention), or to the one level that has a profile
#'   when the fit was not mirrored. Ignored with a warning on regression
#'   and survival fits.
#' @param cutoff Selection threshold on `|local_imp|`. `NULL` (default)
#'   resolves to the per-class `mean(|local_imp|)` (or per-frame mean
#'   for regression and survival). A numeric scalar broadcasts. A named numeric
#'   vector (names a subset of class levels) overrides per class with
#'   fallback to the per-class mean for missing names.
#' @param ivarpro_fit Optional pre-computed [varPro::ivarpro()] result
#'   for the same `object`. Shape-validated.
#'
#' @return A `data.frame` of class `c("gg_ivarpro", "data.frame")`.
#'   Regression and survival: columns
#'   `obs / variable / local_imp / selected`.
#'   Classification: long-format with an extra `class` column.
#'   `variable` is a factor whose levels run in ascending
#'   `mean(|local_imp|)` across all rows, most important last (the unified
#'   ranking axis shared across facets / panels).
#'
#' @references
#' Lu, M. and Ishwaran, H. (2025). Individual variable priority: a
#' model-independent local gradient method for variable importance.
#' \emph{Artificial Intelligence Review}, 58:407.
#'
#' @seealso [gg_varpro()], [gg_vimp()], [gg_beta_varpro()], [varPro::ivarpro()].
#'
#' @examples
#' \donttest{
#' if (requireNamespace("varPro", quietly = TRUE) &&
#'     requireNamespace("MASS", quietly = TRUE)) {
#'   set.seed(1)
#'   v <- varPro::varpro(medv ~ ., data = MASS::Boston, ntree = 50)
#'   iv <- varPro::ivarpro(v)
#'   gg <- gg_ivarpro(v, ivarpro_fit = iv)
#'   plot(gg)
#' }
#' }
#'
#' @export
gg_ivarpro <- function(object, ..., which_obs = NULL, which_class = NULL,
                       cutoff = NULL, ivarpro_fit = NULL) {
  UseMethod("gg_ivarpro", object)
}

#' @export
gg_ivarpro.default <- function(object, ..., which_obs = NULL,
                               which_class = NULL, cutoff = NULL,
                               ivarpro_fit = NULL) {
  stop("gg_ivarpro: expected a 'varpro' object from varPro::varpro(); ",
       "got an object of class ", paste(class(object), collapse = "/"), ".",
       call. = FALSE)
}

#' @export
gg_ivarpro.varpro <- function(object, ..., which_obs = NULL,
                              which_class = NULL, cutoff = NULL,
                              ivarpro_fit = NULL) {
  fam <- object$family
  if (!fam %in% c("regr", "class", "surv")) {
    stop(sprintf(
      paste0("gg_ivarpro supports varPro regression, classification and ",
             "survival fits only; got family = '%s'."),
      fam
    ), call. = FALSE)
  }

  # Capture forwardable args before dispatch (the dots don't pass through
  # to the internal frames).
  dots_use_loo <- if (is.null(ivarpro_fit)) isTRUE(list(...)$use.loo) else NA
  dots_scale   <- if (is.null(ivarpro_fit)) {
    s <- list(...)$scale
    if (is.null(s)) NA_character_ else s[1L]
  } else {
    NA_character_
  }

  iv <- .resolve_ivarpro_fit(ivarpro_fit, object, fam, list(...))

  # Warn on which_class with regression or survival
  if (fam != "class" && !is.null(which_class)) {
    warning("gg_ivarpro: which_class ignored for ",
            if (fam == "surv") "survival" else "regression", " family.",
            call. = FALSE)
    which_class <- NULL
  }

  n_train <- if (fam == "class") nrow(iv[[1L]]) else nrow(iv)
  which_obs <- .validate_which_obs(which_obs, n_train)

  # Survival has the regression shape: one frame, explaining OOB mortality.
  if (fam != "class") {
    return(.gg_ivarpro_regr(object, iv, cutoff, which_obs, ivarpro_fit,
                            dots_use_loo, dots_scale))
  }
  .gg_ivarpro_class(object, iv, cutoff, which_obs, which_class, ivarpro_fit,
                    dots_use_loo, dots_scale)
}

#' @noRd
.resolve_ivarpro_fit <- function(ivarpro_fit, object, fam, dots) {
  external <- NA
  if (is.null(ivarpro_fit)) {
    external <- !is.null(dots[["y.external"]])
    iv <- do.call(varPro::ivarpro, c(list(object), dots))
  } else {
    .validate_ivarpro_fit(ivarpro_fit, object, fam)
    if (length(dots) > 0L) {
      warning(
        "gg_ivarpro: arguments in '...' ignored because ivarpro_fit is supplied.",
        call. = FALSE
      )
    }
    iv <- ivarpro_fit
  }
  # varPro::ivarpro() returns a flat data.frame for binary classification,
  # explaining one class: attr "target" names it, and by default it is the
  # FIRST level, the first column of the OOB probabilities. Normalize to the
  # spec's list-of-K shape with both classes. Because P(other) = 1 - P(target),
  # the other class's local slopes are the target's negated, or equal to them
  # when ivarpro() was run with use.abs = TRUE.
  if (fam == "class" && is.data.frame(iv)) {
    cls_levels <- .ivarpro_class_levels(object)
    target     <- attr(iv, "target")
    if (.ivarpro_binary_target(iv, object, cls_levels, external)) {
      other  <- setdiff(cls_levels, target)
      flip   <- if (isTRUE(attr(iv, "ivarpro.path")$use.abs)) 1 else -1
      iv_oth <- as.data.frame(lapply(iv, function(x) flip * x),
                              check.names = FALSE)
      iv <- stats::setNames(list(iv, iv_oth), c(target, other))[cls_levels]
    } else {
      # Not the forest's own class probability (e.g. a y.external column):
      # there is no class to mirror, so keep the single profile under its
      # target's name when that is a level, else under the last level.
      key <- if (length(target) == 1L && target %in% cls_levels) target else
        cls_levels[length(cls_levels)]
      iv <- stats::setNames(list(iv), key)
    }
  }
  iv
}

#' @noRd
.ivarpro_binary_target <- function(iv, object, cls_levels, external) {
  # Mirroring is exact only when iv explains the forest's own probability of
  # one class. A y.external target can carry a class's name and still be any
  # numeric response, and an ivarpro() result does not record whether
  # y.external was used, so require what we can check:
  #   - a binary response and a single target naming its FIRST level, the
  #     only class an internal binary ivarpro() explains;
  #   - when gg_ivarpro() ran ivarpro() itself, no y.external in '...';
  #   - when ivarpro() saved its data (save.data = TRUE), a saved response
  #     equal to the forest's OOB probability for that level.
  # A precomputed y.external named after the first level and saved without
  # its data cannot be told apart; it is mirrored.
  target <- attr(iv, "target")
  if (length(cls_levels) != 2L || length(target) != 1L ||
      !identical(target, cls_levels[1L]) || isTRUE(external)) {
    return(FALSE)
  }
  .ivarpro_saved_is_oob(iv, object, target)
}

#' @noRd
.ivarpro_saved_is_oob <- function(iv, object, target) {
  # TRUE unless ivarpro() saved a response that is not the forest's OOB
  # probability for `target`; with nothing saved there is nothing to refute.
  saved <- attr(iv, "data")
  col   <- attr(saved, "response.names")[[target]]
  oob   <- object$rf$predicted.oob
  if (is.null(saved) || is.null(col) || is.null(oob) ||
      !target %in% colnames(oob)) {
    return(TRUE)
  }
  isTRUE(all.equal(unname(saved[[col]]), unname(oob[, target])))
}

#' @noRd
.validate_which_obs <- function(which_obs, n_train) {
  if (is.null(which_obs)) return(NULL)
  if (!is.numeric(which_obs) || length(which_obs) != 1L ||
      which_obs != as.integer(which_obs) ||
      which_obs < 1L || which_obs > n_train) {
    stop(sprintf(
      "gg_ivarpro: which_obs = %s is out of range. Valid range: 1..%d.",
      format(which_obs), n_train
    ), call. = FALSE)
  }
  as.integer(which_obs)
}

#' @noRd
.validate_ivarpro_fit <- function(ivarpro_fit, object, fam) {
  xvars <- object$xvar.names
  n_train <- nrow(object$x)

  if (fam != "class") {
    if (!is.data.frame(ivarpro_fit)) {
      stop("gg_ivarpro: ivarpro_fit does not look like a varPro::ivarpro() ",
           "result (expected a data.frame for the regression or survival ",
           "family).",
           call. = FALSE)
    }
    # varPro::ivarpro() may omit columns for variables it deems
    # uninformative; only require at least one xvar column to be present.
    if (length(intersect(xvars, names(ivarpro_fit))) == 0L) {
      stop("gg_ivarpro: ivarpro_fit has no columns matching the predictors.",
           call. = FALSE)
    }
    if (nrow(ivarpro_fit) != n_train) {
      stop(sprintf(
        paste0("gg_ivarpro: ivarpro_fit has %d rows but object trained ",
               "on %d observations."),
        nrow(ivarpro_fit), n_train), call. = FALSE)
    }
  } else {
    cls <- .ivarpro_class_levels(object)
    # varPro::ivarpro() returns a flat data.frame for binary classification
    # (single positive-class frame), and a named list of K frames for
    # multi-class. Accept either shape here.
    if (is.data.frame(ivarpro_fit)) {
      if (length(cls) != 2L) {
        stop("gg_ivarpro: ivarpro_fit does not look like a varPro::ivarpro() ",
             "result (expected a list of data.frames, one per class).",
             call. = FALSE)
      }
      # varPro::ivarpro() may omit columns for variables it deems
      # uninformative; only require at least one xvar column to be present.
      if (length(intersect(xvars, names(ivarpro_fit))) == 0L) {
        stop("gg_ivarpro: ivarpro_fit has no columns matching the predictors.",
             call. = FALSE)
      }
      if (nrow(ivarpro_fit) != n_train) {
        stop(sprintf(
          paste0("gg_ivarpro: ivarpro_fit has %d rows but object trained ",
                 "on %d observations."),
          nrow(ivarpro_fit), n_train), call. = FALSE)
      }
      return(invisible(NULL))
    }
    if (!is.list(ivarpro_fit)) {
      stop("gg_ivarpro: ivarpro_fit does not look like a varPro::ivarpro() ",
           "result (expected a list of data.frames, one per class).",
           call. = FALSE)
    }
    if (!identical(sort(names(ivarpro_fit)), sort(cls))) {
      stop("gg_ivarpro: ivarpro_fit class names mismatch. Expected: ",
           paste(cls, collapse = ", "), ". Got: ",
           paste(names(ivarpro_fit), collapse = ", "), ".",
           call. = FALSE)
    }
    # Each per-class element must be a data.frame with the right row count
    # and at least one predictor column.
    for (k in names(ivarpro_fit)) {
      el <- ivarpro_fit[[k]]
      if (!is.data.frame(el)) {
        stop(sprintf(
          paste0("gg_ivarpro: ivarpro_fit[['%s']] is not a data.frame ",
                 "(got class '%s')."),
          k, class(el)[1L]), call. = FALSE)
      }
      if (nrow(el) != n_train) {
        stop(sprintf(
          paste0("gg_ivarpro: ivarpro_fit[['%s']] has %d rows but object ",
                 "trained on %d observations."),
          k, nrow(el), n_train), call. = FALSE)
      }
      if (length(intersect(xvars, names(el))) == 0L) {
        stop(sprintf(
          "gg_ivarpro: ivarpro_fit[['%s']] has no columns matching the predictors.",
          k), call. = FALSE)
      }
    }
  }
  invisible(NULL)
}

#' @noRd
.ivarpro_class_levels <- function(object) {
  # Same priority chain as gg_beta_varpro classification - y.org first because
  # varPro internally recodes binary y to 0/1.
  if (!is.null(object$y.org) && is.factor(object$y.org)) return(levels(object$y.org))
  if (is.factor(object$y)) return(levels(object$y))
  if (!is.null(attr(object$y, "levels"))) return(attr(object$y, "levels"))
  sort(unique(as.character(object$y)))
}

#' @noRd
.ivarpro_long <- function(mat, xvars) {
  # mat: nrow = n_train, ncol = p (xvars). Returns long-format
  # data.frame (obs, variable, local_imp) with NA cells dropped.
  rows <- list()
  for (j in seq_along(xvars)) {
    col_vals <- mat[[xvars[j]]]
    keep <- which(is.finite(col_vals))
    if (length(keep) == 0L) next
    rows[[j]] <- data.frame(
      obs       = keep,
      variable  = xvars[j],
      local_imp = col_vals[keep],
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0L) {
    return(data.frame(obs = integer(0), variable = character(0),
                      local_imp = numeric(0), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

#' @noRd
.gg_ivarpro_regr <- function(object, iv, cutoff, which_obs, ivarpro_fit,
                             use_loo, scale_arg) {
  # xvar.names, not xvar.org.names: ivarpro() scores the hot-encoded columns,
  # so a factor `g` arrives as `ga`, `gb`, ... and has no column named `g`.
  xvars <- object$xvar.names
  long  <- .ivarpro_long(iv, xvars)

  # Factor levels are REVERSED descending mean(|local_imp|) so the
  # most-important variable lands at the TOP after coord_flip, matching
  # the gg_vimp / gg_varpro convention.
  agg <- tapply(abs(long$local_imp), long$variable, mean, na.rm = TRUE)
  ord_names <- names(sort(agg, decreasing = TRUE))
  long$variable <- factor(long$variable, levels = rev(ord_names))

  resolved_cutoff <- if (is.null(cutoff)) mean(abs(long$local_imp)) else as.numeric(cutoff)
  long$selected <- abs(long$local_imp) >= resolved_cutoff

  if (!is.null(which_obs)) long <- long[long$obs == which_obs, , drop = FALSE]
  ## Rows stay most-important-first (obs ascending within variable); the
  ## reversed factor levels only drive the plot's vertical order.
  long <- long[order(-as.integer(long$variable), long$obs), , drop = FALSE]
  rownames(long) <- NULL

  class(long) <- c("gg_ivarpro", "data.frame")
  attr(long, "provenance") <- list(
    source         = "varPro::ivarpro",
    family         = object$family,
    ntree          = if (!is.null(object$ntree)) as.integer(object$ntree) else NA_integer_,
    cutoff         = stats::setNames(resolved_cutoff, object$family),
    cutoff_default = is.null(cutoff),
    use.loo        = use_loo,
    scale          = scale_arg,
    n_train        = nrow(object$x),
    n_obs          = length(unique(long$obs)),
    n_var          = nlevels(long$variable),
    precomputed    = !is.null(ivarpro_fit),
    xvar.names     = xvars,
    which_obs      = which_obs,
    which_class    = NULL
  )
  long
}

#' @noRd
.gg_ivarpro_class <- function(object, iv, cutoff, which_obs, which_class,
                              ivarpro_fit, use_loo, scale_arg) {
  cls   <- .ivarpro_class_levels(object)
  xvars <- object$xvar.names
  n_cls <- length(cls)

  # Per-class long-format frames
  per_class_long <- lapply(cls, function(c_name) {
    mat <- iv[[c_name]]
    if (is.null(mat)) return(NULL)
    df <- .ivarpro_long(mat, xvars)
    # rep() keeps a 0-row frame (every cell nonfinite) assignable.
    df$class <- rep(c_name, nrow(df))
    df
  })
  long <- do.call(rbind, per_class_long)

  if (nrow(long) == 0L) {
    return(.gg_ivarpro_empty(object, "class", which_obs, which_class,
                             ivarpro_fit, cutoff))
  }

  # Unified factor-level ordering across all (obs, class), REVERSED so the
  # most-important variable lands at the TOP after coord_flip; shared
  # across every class facet for alignment.
  agg <- tapply(abs(long$local_imp), long$variable, mean, na.rm = TRUE)
  ord_names <- names(sort(agg, decreasing = TRUE))
  long$variable <- factor(long$variable, levels = rev(ord_names))

  # Validate which_class
  if (!is.null(which_class)) {
    if (!which_class %in% cls) {
      stop(sprintf(
        "gg_ivarpro: which_class = '%s' is not a level of the response. Levels: %s.",
        which_class, paste(cls, collapse = ", ")
      ), call. = FALSE)
    }
  } else if (n_cls == 2L) {
    # binary default = last factor level that has a profile (a y.external
    # profile is filed under its own target and is not mirrored)
    present <- cls[cls %in% long$class]
    which_class <- present[length(present)]
  }

  # Per-class mean(|local_imp|) for cutoff resolution
  per_class_mean <- vapply(cls, function(c_name) {
    vals <- long$local_imp[long$class == c_name]
    if (length(vals) == 0L) NA_real_ else mean(abs(vals))
  }, numeric(1))
  names(per_class_mean) <- cls

  resolved_cutoff <- .resolve_class_cutoff(cutoff, per_class_mean, cls)

  long$selected <- mapply(function(li, cl) abs(li) >= resolved_cutoff[[cl]],
                          long$local_imp, long$class)

  if (!is.null(which_class)) long <- long[long$class == which_class, , drop = FALSE]
  if (!is.null(which_obs))   long <- long[long$obs   == which_obs,   , drop = FALSE]

  long$class <- factor(long$class, levels = cls)
  ## Within each class, rows stay most-important-first (obs ascending); the
  ## reversed variable factor levels only drive the plot's vertical order.
  long <- long[order(long$class, -as.integer(long$variable), long$obs), ,
               drop = FALSE]
  rownames(long) <- NULL

  class(long) <- c("gg_ivarpro", "data.frame")
  attr(long, "provenance") <- list(
    source         = "varPro::ivarpro",
    family         = "class",
    ntree          = if (!is.null(object$ntree)) as.integer(object$ntree) else NA_integer_,
    cutoff         = resolved_cutoff,
    cutoff_default = is.null(cutoff),
    use.loo        = use_loo,
    scale          = scale_arg,
    n_train        = nrow(object$x),
    n_obs          = length(unique(long$obs)),
    n_var          = nlevels(long$variable),
    precomputed    = !is.null(ivarpro_fit),
    xvar.names     = xvars,
    class_levels   = cls,
    which_obs      = which_obs,
    which_class    = which_class
  )
  long
}

#' @noRd
.gg_ivarpro_empty <- function(object, fam, which_obs, which_class,
                              ivarpro_fit, cutoff) {
  cols <- if (fam == "class") {
    list(obs = integer(0), variable = factor(character(0)),
         class = factor(character(0)),
         local_imp = numeric(0), selected = logical(0))
  } else {
    list(obs = integer(0), variable = factor(character(0)),
         local_imp = numeric(0), selected = logical(0))
  }
  base <- as.data.frame(cols, stringsAsFactors = FALSE)
  class(base) <- c("gg_ivarpro", "data.frame")
  prov <- if (fam == "class") {
    cls <- .ivarpro_class_levels(object)
    list(source = "varPro::ivarpro", family = "class",
         cutoff = stats::setNames(rep(NA_real_, length(cls)), cls),
         cutoff_default = is.null(cutoff),
         n_train = nrow(object$x), n_obs = 0L,
         precomputed = !is.null(ivarpro_fit),
         class_levels = cls,
         which_obs = which_obs, which_class = which_class)
  } else {
    list(source = "varPro::ivarpro", family = "regr",
         cutoff = stats::setNames(NA_real_, "regr"),
         cutoff_default = is.null(cutoff),
         n_train = nrow(object$x), n_obs = 0L,
         precomputed = !is.null(ivarpro_fit),
         which_obs = which_obs, which_class = NULL)
  }
  attr(base, "provenance") <- prov
  base
}

#' @importFrom ggplot2 autoplot
#' @export
autoplot.gg_ivarpro <- function(object, ...) {
  plot(object, ...)
}
