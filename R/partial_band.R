####**********************************************************************
####  Internal: pointwise confidence bands for gg_partial_rfsrc().
####
####  The forest is grown again on B subsamples drawn without replacement,
####  as randomForestSRC::subsample() draws them, and each subsample forest's
####  partial dependence is read on the full forest's grid. The standard error
####  is the delete-d jackknife estimate (Ishwaran and Lu, 2019) that
####  subsample() reports for VIMP. Ported from hvtiRtemplates' rf-bands.R so
####  the two packages draw the same band.
####**********************************************************************

## Bands are drawn for single-event regression, classification and survival
## forests, and not for a two-variable surface.
check_band_model <- function(rf_model, xvar2.name) {
  if (!is.null(xvar2.name)) {
    stop("'band = TRUE' is not available with 'xvar2.name'.", call. = FALSE)
  }
  if (!rf_model$family %in% c("regr", "class", "surv")) {
    stop("'band = TRUE' supports regression, classification and survival ",
         "forests; this forest's family is '", rf_model$family, "'.",
         call. = FALSE)
  }
  invisible(NULL)
}

## subsample()'s default fraction, or the caller's, checked.
band_subratio <- function(n, subratio) {
  if (is.null(subratio)) {
    return(if (n <= 1000) exp(-1) else exp(-1) * sqrt(1000 / n))
  }
  ok <- is.numeric(subratio) && length(subratio) == 1L && !is.na(subratio) &&
    subratio > 0 && subratio <= 0.5
  if (!ok) {
    stop("'subratio' must be NULL or one number above 0 and at most 0.5. ",
         "Above that every subsample forest is nearly the full forest, and ",
         "the band shrinks to its tree-to-tree noise.", call. = FALSE)
  }
  subratio
}

## The groups a subsample is drawn within: event status for a survival
## forest, the class for a classification forest, none for regression. A row
## with a missing outcome (kept under na.action = "na.impute") is a stratum
## of its own.
band_strata <- function(rf_model) {
  missing_label <- "(missing)"
  if (identical(rf_model$family, "surv")) {
    status <- rf_model$yvar[[rf_model$yvar.names[2L]]]
    return(factor(ifelse(is.na(status), missing_label,
                         as.character(status > 0)),
                  levels = c("FALSE", "TRUE",
                             if (anyNA(status)) missing_label)))
  }
  if (identical(rf_model$family, "class")) {
    cls <- factor(rf_model$yvar)
    if (anyNA(cls)) {
      cls <- factor(ifelse(is.na(cls), missing_label, as.character(cls)),
                    levels = c(levels(cls), missing_label))
    }
    return(cls)
  }
  NULL
}

## How many of `b` rows each stratum gives, in proportion to its size, by the
## largest remainder, so the shares sum to exactly b.
band_shares <- function(sizes, b) {
  exact <- b * sizes / sum(sizes)
  share <- floor(exact + 1e-9)
  extra <- b - sum(share)
  if (extra > 0L) {
    pick <- order(exact - share, decreasing = TRUE)[seq_len(extra)]
    share[pick] <- share[pick] + 1
  }
  as.integer(share)
}

## B row sets, each a fraction `subratio` of the training rows, drawn without
## replacement within the strata from R's generator.
band_rows <- function(rf_model, B, subratio) { # nolint: object_name_linter.
  n      <- rf_model$n
  b      <- max(2L, as.integer(round(subratio * n)))
  strata <- band_strata(rf_model)
  draw   <- function() sort(sample.int(n, b))
  if (!is.null(strata)) {
    groups <- split(seq_len(n), strata)
    share  <- band_shares(lengths(groups), b)
    # A class with no rows is missing from every subsample forest, and the
    # partial of a classification forest would then describe another class.
    if (identical(rf_model$family, "class") &&
          any(lengths(groups) > 0L & share == 0L &
                names(groups) != "(missing)")) {
      stop("A subsample of ", b, " observations would hold none of the ",
           "smallest class. Raise 'subratio'.", call. = FALSE)
    }
    draw <- function() {
      sort(unlist(lapply(seq_along(groups), function(k) {
        groups[[k]][sample.int(length(groups[[k]]), share[k])]
      }), use.names = FALSE))
    }
  }
  rows <- lapply(seq_len(B), function(i) draw())
  if (identical(rf_model$family, "surv")) {
    status <- rf_model$yvar[[rf_model$yvar.names[2L]]]
    event  <- !is.na(status) & status > 0
    if (any(vapply(rows, function(r) !any(event[r]), logical(1)))) {
      stop("A subsample of ", b, " observations holds no event. ",
           "Raise 'subratio'.", call. = FALSE)
    }
  }
  rows
}

## A forest grown on `rows` with the settings of `rf_model`, read off the
## fitted object rather than its call, whose variables may not exist here.
## Tree settings, sampling, weights and missing-data handling are carried;
## settings that matter only for importance or performance are not. sampsize
## is rescaled to the same share of the subsample as the full forest took.
band_refit <- function(rf_model, rows, seed) {
  y <- rf_model$yvar.names
  d <- rf_model$xvar
  if (is.data.frame(rf_model$yvar)) {
    d <- cbind(rf_model$yvar, d)
  } else {
    d[[y]] <- rf_model$yvar
  }
  d    <- d[rows, , drop = FALSE]
  tick <- function(v) paste0("`", v, "`")
  fml  <- if (identical(rf_model$family, "surv")) {
    stats::as.formula(sprintf("Surv(%s, %s) ~ .", tick(y[1L]), tick(y[2L])))
  } else {
    stats::as.formula(paste(tick(y), "~ ."))
  }
  grown <- rf_model$forest
  args  <- list(fml, data = d, ntree = rf_model$ntree, mtry = rf_model$mtry,
                nodesize = rf_model$nodesize, nsplit = rf_model$nsplit,
                splitrule = rf_model$splitrule, importance = "none",
                seed = -abs(seed))
  if (isTRUE(rf_model$nodedepth >= 0)) args$nodedepth <- rf_model$nodedepth
  uneven <- function(w) length(unique(w)) > 1L
  if (uneven(rf_model$xvar.wt)) args$xvar.wt <- rf_model$xvar.wt
  if (uneven(rf_model$split.wt)) args$split.wt <- rf_model$split.wt
  if (length(grown$case.wt) == rf_model$n && uneven(grown$case.wt)) {
    args$case.wt <- grown$case.wt[rows]
  }
  if (identical(grown$bootstrap, "by.user")) {
    stop("The forest was grown with bootstrap = \"by.user\", whose samples ",
         "cannot be redrawn for a subsample.", call. = FALSE)
  }
  if (!is.null(grown$bootstrap)) args$bootstrap <- grown$bootstrap
  if (!is.null(grown$samptype)) args$samptype <- grown$samptype
  if (!is.null(grown$sampsize)) {
    full <- if (is.function(grown$sampsize)) {
      grown$sampsize(rf_model$n)
    } else {
      grown$sampsize
    }
    args$sampsize <- max(1, min(length(rows),
                                round(full * length(rows) / rf_model$n)))
  }
  na_action <- grown$na.action
  if (is.null(na_action)) {
    na_action <- if (length(rf_model$imputed.indv)) "na.impute" else "na.omit"
  }
  args$na.action <- na_action
  if (identical(na_action, "na.impute")) args$nimpute <- rf_model$nimpute
  do.call(randomForestSRC::rfsrc, args)
}

## Snap each time to the nearest of `ti`, keeping one value per time so a
## subsample forest's curves line up with the full forest's columns.
snap_times_to <- function(ti, times) {
  vapply(times, function(t) ti[which.min(abs(ti - t))], numeric(1),
         USE.NAMES = FALSE)
}

## Add se, lower and upper to the continuous frame of gg_partial_rfsrc().
partial_band <- function(rf_model, continuous, newx, cat_limit, n_eval, trim,
                         is_surv, partial.time, partial.type,
                         B, subratio) { # nolint: object_name_linter.
  rows  <- band_rows(rf_model, B, subratio)
  seeds <- sample.int(.Machine$integer.max - 1L, B)
  vars  <- unique(continuous$name)
  hat   <- lapply(stats::setNames(vars, vars),
                  function(v) continuous$yhat[continuous$name == v])
  star  <- lapply(hat, function(h) matrix(NA_real_, length(h), B))
  failed <- character()

  for (b in seq_len(B)) {
    fit <- tryCatch(band_refit(rf_model, rows[[b]], seeds[b]),
                    error = function(e) {
                      failed <<- c(failed, conditionMessage(e))
                      NULL
                    })
    if (is.null(fit)) next
    ptime <- if (is_surv) snap_times_to(fit$time.interest, partial.time)
    for (v in vars) {
      # Each subsample forest is read on the full forest's grid: the grid
      # comes from newx, which is the same for every refit.
      val <- tryCatch(
        partial_one_var(v, newx, fit, cat_limit, n_eval, trim, is_surv,
                        ptime, partial.type)$yhat,
        error = function(e) NULL
      )
      if (length(val) == nrow(star[[v]])) star[[v]][, b] <- val
    }
    rm(fit)
  }

  why <- if (length(failed)) {
    paste0(" ", length(failed), " subsample refit",
           if (length(failed) > 1L) "s", " failed: ", failed[1L], ".")
  }
  z <- stats::qnorm(0.975)
  continuous$se <- NA_real_
  for (v in vars) {
    lost <- sum(colSums(is.na(star[[v]])) == nrow(star[[v]]))
    if (lost == B) {
      warning(v, ": none of the ", B, " subsample forests gave a partial ",
              "value; it has no band.", why, call. = FALSE)
    } else if (lost > 0L) {
      warning(v, ": ", lost, " of ", B, " subsample forests gave no partial ",
              "value; its band rests on the other ", B - lost, ".", why,
              call. = FALSE)
    }
    se <- sqrt(subratio * rowMeans((star[[v]] - hat[[v]])^2, na.rm = TRUE))
    se[is.nan(se)] <- NA_real_
    continuous$se[continuous$name == v] <- se
  }
  continuous$lower <- continuous$yhat - z * continuous$se
  continuous$upper <- continuous$yhat + z * continuous$se
  continuous
}
