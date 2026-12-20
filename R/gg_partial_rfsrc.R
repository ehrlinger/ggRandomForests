##=============================================================================
#' Partial dependence data from an rfsrc model
#'
#' A partial dependence curve marginalizes the forest's prediction over all
#' other predictors: for each evaluation point of the target variable, the
#' forest scores every training observation with that value substituted in,
#' then averages the result.  What you get is the average effect of the target
#' variable after "integrating out" the rest, a curve that would be flat if
#' the variable carried no signal.
#'
#' This function builds those curves for one or more predictors by calling
#' \code{\link[randomForestSRC]{partial.rfsrc}} and then tidy-stacking the
#' results into separate data frames for continuous and categorical variables.
#' Unlike \code{\link{gg_partial}} (which wraps \code{plot.variable}), you
#' pass the fitted \code{rfsrc} object directly, with no intermediate
#' \code{plot.variable} step.
#'
#' For survival forests, the marginalized quantity depends on
#' \code{partial.type}: survival probability (\code{"surv"}), cumulative
#' hazard function (\code{"chf"}), or expected mortality (\code{"mort"}).
#' You can request the curve at one or more time horizons via
#' \code{partial.time}; the resulting data have a \code{time} column so the
#' plot layers them as separate colored lines.  Mortality is the exception: it
#' is summed over every event time, so \code{partial.time} has no effect on it
#' and the data carry no \code{time} column.
#'
#' @section Survival forests and \code{partial.time}:
#' \code{\link[randomForestSRC]{partial.rfsrc}} expects every value in
#' \code{partial.time} to be an exact member of the model's
#' \code{time.interest} vector, the unique observed event times stored in the
#' fitted object.  Pass an arbitrary time, even a plausible one such as
#' \code{c(1, 3)} for a study measured in years, and you get a C-level
#' prediction error from inside \code{partial.rfsrc}.
#'
#' \code{gg_partial_rfsrc} takes care of this: every element of
#' \code{partial.time} is silently snapped to its nearest
#' \code{time.interest} value before the call.  To target a specific
#' follow-up horizon, find the closest grid point yourself and pass it
#' explicitly:
#'
#' \preformatted{
#' ti  <- rf_model$time.interest
#' t1  <- ti[which.min(abs(ti - 1))]   # nearest to 1 year
#' pd  <- gg_partial_rfsrc(rf_model, xvar.names = "x", partial.time = t1)
#' }
#'
#' The snap is silent, and it matters most before the first event: every
#' request earlier than the first event time returns that first event's
#' curve, so partials at, say, 10, 30 and 60 days come back identical in a
#' sample whose first death is later. Check the \code{time} column of the
#' result, and choose horizons after the first event.
#'
#' @section Logical predictor columns:
#' \code{\link[randomForestSRC]{partial.rfsrc}} does not handle
#' \code{logical} predictor columns correctly in survival forests
#' (randomForestSRC <= 3.5.1).  If your training data contains binary 0/1
#' columns, convert them to \code{\link{factor}} rather than \code{logical}
#' before fitting the model.
#'
#' @param rf_model A fitted \code{\link[randomForestSRC]{rfsrc}} object.
#' @param xvar.names Character vector of predictor names for which partial
#'   dependence should be computed. Must be a subset of \code{rf_model$xvar.names}.
#' @param xvar2.name Optional single character name of a grouping variable in
#'   \code{newx}. When supplied, partial dependence is computed separately for
#'   each unique value of this column in \code{newx}, with the variable held
#'   at that value for every training observation, and a \code{grp} column is
#'   appended. For a continuous variable, set \code{newx[[xvar2.name]]} to a
#'   short grid first, since every distinct value costs one more
#'   \code{partial.rfsrc()} call for each variable in \code{xvar.names}. A
#'   factor keeps its level labels in \code{grp}, as a factor in the model's
#'   level order.
#' @param newx Optional \code{data.frame} that sets the evaluation grid, not
#'   the data being averaged over. Each of \code{xvar.names} is evaluated at
#'   the quantile grid (or unique levels) of its column in \code{newx}, and
#'   \code{xvar2.name} takes its values from the same place. The average is
#'   always taken over the training data held in \code{rf_model} (see
#'   \code{\link[randomForestSRC]{partial.rfsrc}}), so overwriting any other
#'   column of \code{newx} has no effect on \code{yhat}; to hold a second
#'   variable fixed, pass it as \code{xvar2.name}. Defaults to
#'   \code{rf_model$xvar}. All column names must match
#'   \code{rf_model$xvar.names}.
#' @param partial.time Numeric vector of desired time points for survival
#'   forests (ignored for regression/classification).  Values are automatically
#'   snapped to the nearest entry in \code{rf_model$time.interest}; see the
#'   \strong{Survival forests} section below.  When \code{NULL} (default),
#'   three quartile points of \code{time.interest} are used.  Has no effect
#'   with \code{partial.type = "mort"}.
#' @param partial.type Character; type of predicted value for survival
#'   forests, passed through to \code{\link[randomForestSRC]{partial.rfsrc}}.
#'   One of \code{"surv"} (default), \code{"chf"}, or \code{"mort"}. Ignored
#'   for non-survival forests. \code{partial.rfsrc()} requires a non-\code{NULL}
#'   value for survival families; supplying it here avoids a cryptic
#'   \dQuote{argument is of length zero} error from the underlying C code.
#' @param cat_limit Variables with fewer than \code{cat_limit} unique values in
#'   \code{newx} are treated as categorical; all others are continuous.
#'   Defaults to 10.
#' @param n_eval Number of evaluation points for continuous variables. Instead
#'   of passing all observed values (which can be slow, especially for survival
#'   forests), continuous predictors are evaluated on a quantile grid of this
#'   many points. Categorical variables always use all unique levels.
#'   Defaults to 25.
#' @param trim Fraction of each tail of a continuous predictor to leave out of
#'   its evaluation grid. The grid runs from the \code{trim} to the
#'   \code{1 - trim} quantile of the training data, rather than from its
#'   minimum to its maximum, where each end point rests on a single
#'   observation. The default, 0.05, spans the 5th to 95th percentile;
#'   \code{trim = 0} restores the full observed range. Must be at least 0 and
#'   below 0.5. Categorical predictors are not trimmed, and neither is a grid
#'   you supply through \code{newx}: its values are used as given. A variable
#'   so concentrated that trimming would leave fewer than two distinct values
#'   keeps its full range.
#' @param band Logical; when \code{TRUE}, add a pointwise 95\% confidence band
#'   to each continuous curve. See the \strong{Confidence bands} section.
#'   Defaults to \code{FALSE}.
#' @param B Number of subsample forests grown for the band. 100, the
#'   \code{\link[randomForestSRC]{subsample}} default, is enough for a
#'   report; 25 to 50 shows the band's shape for a first look.
#' @param subratio Fraction of the training observations in each subsample.
#'   \code{NULL} (default) uses the \code{subsample()} rule: \eqn{e^{-1}}
#'   (about 0.37) up to 1000 observations, and \eqn{e^{-1}\sqrt{1000/n}}
#'   above. Must lie above 0 and at most 0.5.
#'
#' @section Confidence bands:
#' With \code{band = TRUE} the forest is grown again on \code{B} subsamples of
#' the training data, each drawn without replacement and holding a fraction
#' \code{subratio} of the observations, as
#' \code{\link[randomForestSRC]{subsample}} draws them: within event status
#' for a survival forest and within class for a classification forest. Every
#' subsample forest keeps the full forest's settings, and its partial
#' dependence is evaluated on the full forest's grid, at the same time
#' horizons. The standard error at each grid point is a subsampling estimate,
#' scaled by the subsample fraction and centered at the full forest: the
#' estimate \code{subsample()} reports for variable importance as
#' \code{se.jk.Z}, which Ishwaran and Lu (2019) call a delete-d jackknife,
#' \deqn{SE = \sqrt{\frac{r}{B} \sum_b (\hat{f}_b(x) - \hat{f}(x))^2},}{SE
#'   = sqrt(r / B * sum_b (f_b(x) - f(x))^2),}
#' where \eqn{r} is \code{subratio}, \eqn{\hat{f}} the full forest's curve
#' and \eqn{\hat{f}_b} the \eqn{b}th subsample forest's. The band is
#' \eqn{\hat{f}(x) \pm 1.96\,SE}{f(x) +/- 1.96 SE}.
#'
#' The band is a nominal 95\% interval, and it is pointwise, not simultaneous:
#' it describes the uncertainty at each value of the variable on its own, and
#' the whole curve lies inside it less often than that. It describes the
#' forest's partial dependence estimate, not the true effect of the variable.
#' Two effects pull its width in opposite directions. The textbook delete-d
#' jackknife scales by \eqn{m/(n - m)}, about 0.58 at the default
#' \code{subratio}, not by \eqn{r = m/n}, about 0.37, so before centering
#' this standard error is about 0.8 of that one. Centering at the full forest
#' adds the squared difference between the subsample forests' mean curve and
#' the full curve, and part of that difference is bias: forests grown on
#' fewer observations give smoother curves. Whether the two cancel has not
#' been checked; no coverage guarantee has been established for partial
#' dependence.
#'
#' The cost is about \code{B * subratio} fits of the full forest, plus one
#' \code{partial.rfsrc()} call per variable per subsample. Bands are drawn for
#' continuous predictors only, and only for regression, classification and
#' (single event) survival forests, without \code{xvar2.name}. For a survival
#' forest, a subsample forest holds only the event times in its subsample, so
#' each horizon is read at its last event time at or before that horizon,
#' never a later one; before its first event, survival is 1 and the CHF 0.
#' Mortality (\code{partial.type = "mort"}) has no band: it sums the
#' cumulative hazard over the event times, so it scales with the number of
#' events, and a subsample forest, holding about \code{subratio} of them,
#' reports a curve on a different scale. A subsample whose refit fails is
#' dropped, with a warning, and the band rests on the rest.
#'
#' @references
#' Ishwaran H. and Lu M. (2019). Standard errors and confidence intervals for
#' variable importance in random forest regression, classification, and
#' survival. \emph{Statistics in Medicine}, 38(4), 558--582.
#' \doi{10.1002/sim.7803}.
#'
#' @return A named list with two elements:
#'   \describe{
#'     \item{continuous}{A \code{data.frame} with columns \code{x} (numeric),
#'       \code{yhat}, \code{name} (variable name), and optionally \code{grp}
#'       (the level of \code{xvar2.name}) and \code{time} (survival forests
#'       with \code{partial.type} \code{"surv"} or \code{"chf"}) for all
#'       continuous predictors. With \code{band = TRUE} it also carries
#'       \code{se}, \code{lower} and \code{upper}.}
#'     \item{categorical}{A \code{data.frame} with the same columns but
#'       \code{x} kept as a \code{factor} (levels in the model's level order,
#'       not alphabetical), for low-cardinality predictors. Unlike
#'       \code{continuous}, it is not averaged: there is one row per training
#'       observation per level (and per time point), so
#'       \code{\link{plot.gg_partial_rfsrc}} draws it as box plots. Average
#'       \code{yhat} within \code{x} for the partial dependence value.}
#'   }
#'   The training values of each continuous predictor are kept in the
#'   \code{"observed"} attribute (columns \code{name} and \code{x}), for the
#'   rug \code{\link{plot.gg_partial_rfsrc}} draws.
#'
#' @seealso \code{\link{gg_partial}}, \code{\link[randomForestSRC]{partial.rfsrc}},
#'   \code{\link[randomForestSRC]{get.partial.plot.data}}
#'
#' @examples
#' ## ------------------------------------------------------------
#' ##
#' ## regression
#' ##
#' ## ------------------------------------------------------------
#'
#' airq.obj <- randomForestSRC::rfsrc(Ozone ~ ., data = airquality, ntree = 100)
#'
#' ## partial effect for wind
#' prt_dta <- gg_partial_rfsrc(airq.obj,
#'                        xvar.names = c("Wind"))
#'
#' \donttest{
#' ## with a pointwise 95% band from 25 subsample forests
#' set.seed(42)
#' prt_band <- gg_partial_rfsrc(airq.obj, xvar.names = "Wind",
#'                              band = TRUE, B = 25)
#' plot(prt_band)
#' }
#'
#' @note For survival forests this function defaults to
#'   \code{partial.type = "surv"}, so \code{yhat} is a survival probability on
#'   \eqn{[0, 1]}. \code{\link{gg_partial}} wraps
#'   \code{randomForestSRC::plot.variable} instead, which defaults to
#'   \code{surv.type = "mort"} and therefore yields \emph{mortality} (an
#'   expected event count). The two entry points consequently report different
#'   quantities by default; check the y-axis label, which each records on the
#'   returned object.
#'
#' @importFrom dplyr mutate filter select all_of
#' @export
gg_partial_rfsrc <- function(rf_model,
                             xvar.names = NULL,
                             xvar2.name = NULL,
                             newx = NULL,
                             partial.time = NULL,
                             partial.type = c("surv", "chf", "mort"),
                             cat_limit = 10,
                             n_eval = 25,
                             trim = 0.05,
                             band = FALSE,
                             B = 100, # nolint: object_name_linter. B is subsample()'s name for it.
                             subratio = NULL) {
  # Validate before dereferencing. $xvar and $xvar.names on a non-forest give
  # NULL, and the ncol()/sum() comparison below then fails with base R's
  # "argument is of length zero" rather than naming the real problem.
  if (!inherits(rf_model, "rfsrc")) {
    stop("gg_partial_rfsrc: expected an 'rfsrc' object; ",
         "got an object of class ", paste(class(rf_model), collapse = "/"), ".",
         call. = FALSE)
  }

  # Trim only the grid taken from the training data. A grid the caller built
  # through newx is used as given.
  default_grid <- is.null(newx)
  if (default_grid) {
    newx <- rf_model$xvar
  }

  if (sum(colnames(newx) %in% rf_model$xvar.names) != ncol(newx)) {
    stop("newx must be a dataframe with the same columns used to train the rfsrc object")
  }

  if (!is.null(xvar.names)) {
    if (sum(xvar.names %in% colnames(newx)) != length(xvar.names)) {
      stop("xvar.names contains column names not found in the rfsrc object")
    }
  }

  v         <- validate_partial_args(n_eval, cat_limit)
  n_eval    <- v$n_eval
  cat_limit <- v$cat_limit
  trim      <- validate_trim(trim)
  if (!(isTRUE(band) || isFALSE(band))) {
    stop("'band' must be TRUE or FALSE.", call. = FALSE)
  }
  trim_grid <- if (default_grid) trim else 0

  is_surv <- !is.null(rf_model$family) && grepl("surv", rf_model$family)
  if (is_surv) {
    partial.time <- snap_partial_time(rf_model, partial.time)
    # partial.rfsrc() requires a non-NULL partial.type for survival forests;
    # NULL triggers a zero-length comparison inside the C code.
    partial.type <- match.arg(partial.type)
  } else {
    partial.type <- NULL
  }

  if (band) {
    check_band_model(rf_model, xvar2.name, partial.type)
    B        <- validate_scalar_int(B, "B", 2L) # nolint: object_name_linter.
    subratio <- band_subratio(rf_model$n, subratio)
  }

  if (is.null(xvar2.name)) {
    pdta <- partial_no_group(xvar.names, newx, rf_model,
                             cat_limit, n_eval, trim_grid, is_surv, partial.time,
                             partial.type)
  } else {
    pdta <- partial_with_group(xvar.names, xvar2.name, newx, rf_model,
                               cat_limit, n_eval, trim_grid, is_surv, partial.time,
                               partial.type)
  }

  result <- split_partial_result(do.call("rbind", pdta))
  if (band && nrow(result$continuous) > 0L) {
    result$continuous <- partial_band(rf_model, result$continuous, newx,
                                      cat_limit, n_eval, trim_grid, is_surv,
                                      partial.time, partial.type, B, subratio)
    attr(result, "band") <- list(B = B, subratio = subratio)
  }
  attr(result, "observed") <- observed_values(rf_model, result$continuous)
  # Carry partial.type so plot.gg_partial_rfsrc() can pick the correct
  # y-axis label (Survival / CHF / Mortality).
  attr(result, "partial.type") <- partial.type
  result <- .set_provenance(result, rf_model)
  result
}

## ---- unexported helpers -------------------------------------------------------

## Check that x is a single non-NA numeric >= min_val; return as integer.
validate_scalar_int <- function(x, name, min_val = 2L) {
  ok <- is.numeric(x) && length(x) == 1L && is.finite(x) && x >= min_val
  if (!ok) {
    stop(sprintf("'%s' must be a single integer >= %d.", name, min_val),
         call. = FALSE)
  }
  as.integer(x)
}

## Validate and coerce n_eval / cat_limit.
validate_partial_args <- function(n_eval, cat_limit) {
  list(
    n_eval    = validate_scalar_int(n_eval,    "n_eval",    2L),
    cat_limit = validate_scalar_int(cat_limit, "cat_limit", 2L)
  )
}

## Check trim: one number in [0, 0.5).
validate_trim <- function(trim) {
  ok <- is.numeric(trim) && length(trim) == 1L && !is.na(trim) &&
    trim >= 0 && trim < 0.5
  if (!ok) {
    stop("'trim' must be a single number at least 0 and below 0.5.",
         call. = FALSE)
  }
  trim
}

## Drop the values of x below its `trim` quantile and above its `1 - trim`
## quantile. type = 2 matches quantile_pts(), so the trimmed grid's ends are
## observed values.
trim_support <- function(x, trim) {
  if (trim <= 0) return(x)
  lim  <- stats::quantile(x, probs = c(trim, 1 - trim), type = 2, names = FALSE)
  kept <- x[x >= lim[1L] & x <= lim[2L]]
  # A variable with most of its mass on one value (a zero-inflated lab value,
  # say) would trim to a single point and draw no curve; keep its full range.
  if (length(unique(kept)) < 2L) return(x)
  kept
}

## The training values of each continuous predictor in `continuous`, for the
## plot's rug. They come from the forest, the data the partial averages over,
## not from newx, which only sets the grid.
observed_values <- function(rf_model, continuous) {
  vars <- unique(continuous$name)
  obs  <- lapply(vars, function(v) {
    x <- rf_model$xvar[[v]]
    x <- as.numeric(x[!is.na(x)])
    data.frame(name = rep(v, length(x)), x = x)
  })
  if (length(obs) == 0L) return(data.frame(name = character(), x = numeric()))
  do.call("rbind", obs)
}

## Snap requested time points to the nearest values in time.interest.
snap_partial_time <- function(rf_model, partial.time) {
  ti <- rf_model$time.interest
  if (is.null(partial.time)) {
    partial.time <- quantile(ti, probs = c(0.25, 0.5, 0.75), names = FALSE)
  }
  snapped <- sapply(partial.time,
                    function(t) ti[which.min(abs(ti - t))],
                    USE.NAMES = FALSE)
  unique(snapped)
}

## Integer codes for the factor levels present in `values`, in the fitted
## model's coding. partial.rfsrc() imposes a level by its code in the model, so
## the codes must come from the model's levels, not from newx's: newx is only
## checked by column name, and a factor re-levelled there would otherwise pass
## one level's code under another's label. Returns the codes and the labels
## that go with them, in the model's level order.
model_level_codes <- function(values, xname, rf_model) {
  model_levels <- levels(rf_model$xvar[[xname]])
  if (is.null(model_levels)) model_levels <- levels(values)
  present <- as.character(unique(values[!is.na(values)]))
  unknown <- setdiff(present, model_levels)
  if (length(unknown) > 0L) {
    stop(sprintf("'newx$%s' has level(s) the forest was not trained on: %s",
                 xname, paste(unknown, collapse = ", ")), call. = FALSE)
  }
  present <- model_levels[model_levels %in% present]
  list(codes = match(present, model_levels), labels = present,
       levels = model_levels)
}

## Build the evaluation grid (xval vector + categorical flag) for one variable.
make_eval_grid <- function(xname, newx, cat_limit, n_eval, rf_model,
                           trim = 0) {
  # Use `[[` to preserve the column's class (factor, character, numeric, …).
  # unlist(dplyr::select(...)) would coerce factors to their integer codes,
  # losing the level labels we need for the cat_limit check and for mapping
  # partial.rfsrc()'s numeric output back to labels (see partial_one_var()).
  xval <- newx[[xname]]
  xval <- xval[!is.na(xval)]
  if (length(xval) == 0L) {
    warning(sprintf(
      "Variable '%s' contains only NA values in 'newx'; skipping partial dependence.",
      xname
    ), call. = FALSE)
    return(NULL)
  }
  gr <- is.factor(xval) || is.character(xval) || length(unique(xval)) < cat_limit
  flevels <- NULL
  if (is.factor(xval)) {
    # partial.rfsrc() imposes a factor level by its INTEGER CODE -- internally
    # it does as.numeric(partial.values). Passing the labels coerces character
    # levels ("No"/"Yes") to NA, or numeric-looking labels ("4"/"6"/"8") to
    # out-of-range codes, and every level collapses to a single value. Pass the
    # codes here and relabel get.partial.plot.data()'s output in partial_one_var().
    lv      <- model_level_codes(xval, xname, rf_model)
    flevels <- lv$levels                      # the model's levels, by code
    xval    <- lv$codes                       # codes in the model's factor coding
  } else if (!gr) {
    # Trim the tails first, so the grid's end points sit where the variable
    # still has support, then spread n_eval points over what is left.
    xval <- trim_support(xval, trim)
    xval <- if (length(unique(xval)) > n_eval) {
      quantile_pts(xval, groups = n_eval)
    } else {
      sort(unique(xval))
    }
  } else {
    xval <- sort(unique(xval))
  }
  list(xval = xval, categorical = gr, flevels = flevels)
}

## Thin wrapper around partial.rfsrc that builds the argument list.
call_partial_rfsrc <- function(rf_model, xname, xval,
                                is_surv, partial.time, partial.type,
                                xvar2.name = NULL, x2val = NULL) {
  args <- list(
    object         = rf_model,
    partial.xvar   = xname,
    partial.values = xval
  )
  if (!is.null(xvar2.name)) {
    args$partial.xvar2   <- xvar2.name
    args$partial.values2 <- x2val
  }
  if (is_surv) {
    args$partial.time <- partial.time
    args$partial.type <- partial.type
  }
  do.call(randomForestSRC::partial.rfsrc, args)
}

## Process a single predictor variable and return a tidy data.frame (or NULL).
partial_one_var <- function(xname, newx, rf_model,
                            cat_limit, n_eval, trim, is_surv, partial.time,
                            partial.type,
                            xvar2.name = NULL, x2val = NULL) {
  eg <- make_eval_grid(xname, newx, cat_limit, n_eval, rf_model, trim)
  if (is.null(eg)) return(NULL)
  xval <- eg$xval
  gr   <- eg$categorical
  partial.obj <- call_partial_rfsrc(rf_model, xname, xval,
                                     is_surv, partial.time, partial.type,
                                     xvar2.name, x2val)
  pout    <- randomForestSRC::get.partial.plot.data(partial.obj, granule = gr)
  # Factor levels were passed to partial.rfsrc() as integer codes; map the
  # numeric x that comes back to the original level labels.
  if (!is.null(eg$flevels)) {
    pout$x <- eg$flevels[as.integer(pout$x)]
  }
  # Survival forests with >1 partial.time return yhat as an
  # [length(partial.values) x length(partial.time)] matrix; expand to long form
  # so each (x, time) pair is its own row. For non-survival or single-time
  # cases yhat is already a vector of length(partial.values).
  if (is.matrix(pout$yhat)) {
    pt <- if (!is.null(pout$partial.time)) pout$partial.time else seq_len(ncol(pout$yhat))
    out_dta <- data.frame(
      x    = rep(pout$x, times = length(pt)),
      yhat = as.numeric(pout$yhat),
      time = rep(pt, each = length(pout$x))
    )
  } else {
    out_dta <- data.frame(x = pout$x, yhat = pout$yhat)
    # Mortality is summed over every event time, so it has no time point of
    # its own: partial.rfsrc() returns one value per x and only echoes
    # partial.time back. Leave the column off rather than stamp it on.
    if (!is.null(pout$partial.time) && !identical(partial.type, "mort")) {
      out_dta$time <- pout$partial.time
    }
  }
  out_dta$name <- xname
  out_dta$type <- c("continuous", "categorical")[gr + 1L]
  out_dta
}

## Compute partial dependence across xvar.names (no grouping variable).
partial_no_group <- function(xvar.names, newx, rf_model,
                             cat_limit, n_eval, trim, is_surv, partial.time,
                             partial.type) {
  pdta <- lapply(xvar.names, partial_one_var,
                 newx = newx, rf_model = rf_model,
                 cat_limit = cat_limit, n_eval = n_eval, trim = trim,
                 is_surv = is_surv, partial.time = partial.time,
                 partial.type = partial.type)
  Filter(Negate(is.null), pdta)
}

## Compute partial dependence across xvar.names for each level of xvar2.name.
partial_with_group <- function(xvar.names, xvar2.name, newx, rf_model,
                               cat_limit, n_eval, trim, is_surv, partial.time,
                               partial.type) {
  xv2 <- unique(newx[[xvar2.name]])
  xv2 <- xv2[!is.na(xv2)]
  grp_labels <- xv2
  if (is.factor(xv2)) {
    # As in make_eval_grid(): partial.rfsrc() imposes a factor level by its
    # integer code in the model, so pass those codes and label grp with the
    # model's levels.
    lv         <- model_level_codes(xv2, xvar2.name, rf_model)
    grp_labels <- factor(lv$labels, levels = lv$labels)
    xv2        <- lv$codes
  }
  if (length(xv2) == 0L) {
    stop(sprintf(
      "Grouping variable '%s' contains only NA values in 'newx'; cannot compute surface partial dependence.",
      xvar2.name
    ), call. = FALSE)
  }
  pdta <- lapply(seq_along(xv2), function(i) {
    x2val <- xv2[i]
    p1dta <- lapply(xvar.names, partial_one_var,
                    newx = newx, rf_model = rf_model,
                    cat_limit = cat_limit, n_eval = n_eval, trim = trim,
                    is_surv = is_surv, partial.time = partial.time,
                    partial.type = partial.type,
                    xvar2.name = xvar2.name, x2val = x2val)
    p1dta <- Filter(Negate(is.null), p1dta)
    if (length(p1dta) == 0L) return(NULL)
    p1dta        <- do.call("rbind", p1dta)
    p1dta$grp    <- grp_labels[i]
    p1dta
  })
  Filter(Negate(is.null), pdta)
}

## Split the combined data.frame into continuous / categorical and stamp class.
split_partial_result <- function(pdta) {
  cont_idx        <- pdta$type == "continuous"
  continuous      <- pdta[cont_idx, , drop = FALSE]
  continuous$x    <- as.numeric(continuous$x)
  continuous$type <- NULL
  categorical      <- pdta[!cont_idx, , drop = FALSE]
  categorical$type <- NULL
  # Keep the model's factor-level order. The rows arrive blocked by level in
  # ascending code order (i.e. the model's level order), so first-appearance is
  # that order; make x a factor so plot.gg_partial_rfsrc()'s factor(x) does not
  # re-sort the levels alphabetically.
  if (nrow(categorical) > 0L) {
    categorical$x <- factor(categorical$x, levels = unique(categorical$x))
  }
  result <- list(continuous = continuous, categorical = categorical)
  class(result) <- "gg_partial_rfsrc"
  result
}
