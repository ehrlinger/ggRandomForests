####**********************************************************************
####**********************************************************************
####
####  ----------------------------------------------------------------
####  Written by:
####    John Ehrlinger, Ph.D.
####
####    email:  john.ehrlinger@gmail.com
####    URL:    https://github.com/ehrlinger/ggRandomForests
####  ----------------------------------------------------------------
####
####**********************************************************************
####**********************************************************************
#' Variable Importance (VIMP) data object
#'
#' \code{gg_vimp} extracts the variable importance (VIMP) information from a
#' \code{\link[randomForestSRC]{rfsrc}} or \code{\link[randomForest]{randomForest}}
#' object and reshapes it into a tidy data set.
#'
#' @param object A \code{\link[randomForestSRC]{rfsrc}} object, the output from
#' \code{\link[randomForestSRC]{vimp}} or
#' \code{\link[randomForestSRC]{subsample}}, or a fitted
#' \code{\link[randomForest]{randomForest}}.
#' @param nvar Number of variables to include in the output.
#' @param ... arguments passed to the \code{\link[randomForestSRC]{vimp.rfsrc}}
#' function if the \code{\link[randomForestSRC]{rfsrc}} object does not contain
#' importance information.
#'
#' @details
#' \code{gg_vimp()} reports whatever importance the forest stored; it computes
#' nothing itself, except for an \code{rfsrc} fit that stored no importance
#' (see below).  The importance this documentation describes is
#' \strong{permutation (Breiman-Cutler) variable importance}: the forest
#' permutes a variable's observed values across the out-of-bag (OOB) cases,
#' runs those perturbed cases down the already-grown trees, and measures how
#' much the OOB prediction error climbs.
#' That perturbation is synthetic (the variable's link to the response is
#' broken on purpose) so a large increase means the variable was carrying
#' genuine signal; near-zero or negative values mean it added noise or nothing
#' at all.
#'
#' \strong{A \code{randomForest} fit needs \code{importance = TRUE} to give you
#' this.}  \code{randomForest::randomForest()} defaults to
#' \code{importance = FALSE}, and that fit stores only a node-impurity measure
#' (\code{IncNodePurity}, RSS, for regression; \code{MeanDecreaseGini} for
#' classification), which is not a permutation quantity and is not comparable
#' to one.  It is the only importance the forest kept, so
#' it is what \code{gg_vimp()} reports, in the \code{vimp} column, same as any
#' other.  Nothing marks the difference in the plot.  So
#' \code{gg_vimp(randomForest(y ~ ., data))} ranks by node purity; pass
#' \code{importance = TRUE} and you get permutation VIMP (\code{\%IncMSE} for
#' regression), and
#' \code{colnames(object$importance)} tells you which one you have.
#' \code{randomForestSRC::rfsrc()} has a trap of its own: since
#' randomForestSRC 2.14.0, \code{importance = TRUE} means \code{"anti"}
#' (anti-split) VIMP, which assigns each OOB case to the opposite daughter
#' node rather than permuting.  It is faster but not the same quantity.  Ask
#' for \code{importance = "permute"} to get permutation VIMP.  For an
#' \code{rfsrc} fit, the \code{vimp_type} attribute of the result records the
#' method the forest used (\code{"anti"}, \code{"permute"}, ...), so
#' \code{attr(gg_vimp(fit), "vimp_type")} tells you which one you have.  The
#' method is read from \code{object$forest$importance}, so the attribute is
#' \code{NULL} for a \code{randomForest} fit and for an \code{rfsrc} fit
#' grown with \code{forest = FALSE}.  When
#' an \code{rfsrc} fit stored no importance at all, \code{gg_vimp()} warns and
#' computes it with \code{randomForestSRC::vimp(importance = "permute")}.
#'
#' When a \code{randomForest} fit carries both measures, \code{gg_vimp()}
#' reports the permutation one and leaves node purity out of the ranking;
#' the two run on different scales and mean different things, so putting them
#' in one ordering would be meaningless.  Read
#' \code{randomForest::importance(object)} if you want both.  A classification
#' fit names that pair \code{MeanDecreaseAccuracy} and \code{MeanDecreaseGini},
#' and stores a permutation column per class besides.  Those per-class columns
#' are all permutation measures on one scale, so \code{gg_vimp()} keeps them
#' together, names each in the \code{set} column, and drops only the Gini one.
#'
#' \code{\link{gg_varpro}()} takes the opposite route, comparing local
#' estimators on real observed data through varPro's release rules, with no
#' permutation and no synthetic features.  The two approaches answer "which
#' variables matter?" by opposite mechanisms, so a variable can rank
#' differently under each, and that disagreement is itself informative: it
#' often signals interaction structure or non-monotone effects that one
#' mechanism surfaces and the other obscures.
#'
#' For survival forests, VIMP is measured against the ensemble cumulative
#' hazard function (CHF); the error metric is one minus the concordance index
#' (C-statistic).  Variables with non-positive VIMP are flagged in the
#' \code{positive} column and colored differently by
#' \code{\link{plot.gg_vimp}}.
#'
#' @return \code{gg_vimp} object. A \code{data.frame} of VIMP measures in rank
#'   order, with columns \code{vars}, \code{set} (the importance measure),
#'   \code{vimp} and \code{positive}. A classification forest with class-wise
#'   permutation importance has one set per class plus the overall measure; a
#'   \code{randomForest} classification fit grown with
#'   \code{importance = FALSE} stores only node impurity, so it has a single
#'   set. When \code{randomForest} objects lack stored
#'   importance values a warning is issued and \code{NA} placeholders (columns
#'   \code{vimp}, \code{vars} and \code{positive}) are returned so plots remain
#'   reproducible. For an \code{rfsrc} fit, the \code{vimp_type} attribute
#'   names the VIMP method (for example \code{"anti"} or \code{"permute"}).
#'   It is \code{NULL} for a \code{randomForest} fit and for an \code{rfsrc}
#'   fit grown with \code{forest = FALSE} (the method is read from
#'   \code{object$forest$importance}).
#'
#'   For a \code{\link[randomForestSRC]{subsample}} result the frame also has
#'   columns \code{se}, \code{lower} and \code{upper}: the delete-d
#'   jackknife standard error of each VIMP (Ishwaran and Lu, 2019), from
#'   \code{extract.subsample(object, standardize = FALSE)$se.jk.Z}, and the
#'   VIMP plus or minus \code{qnorm(0.975)} of them, a nominal 95\%
#'   interval.  The VIMP itself is the full forest's, unchanged.
#'   \code{randomForestSRC} gives the standard error for the overall measure
#'   only, so a classification forest's class-wise sets carry \code{NA}
#'   there, as does the single class a \code{which.outcome} call selects.
#'   \code{\link{plot.gg_vimp}} draws the interval as an error bar.
#'
#' @seealso \code{\link{plot.gg_vimp}} \code{\link[randomForestSRC]{rfsrc}}
#' @seealso \code{\link[randomForestSRC]{vimp}} \code{\link{gg_varpro}}
#'
#' @references
#' Ishwaran H. (2007). Variable importance in binary regression trees and
#' forests, \emph{Electronic J. Statist.}, 1:519-537.
#'
#' Ishwaran H. and Lu M. (2019). Standard errors and confidence intervals for
#' variable importance in random forest regression, classification, and
#' survival. \emph{Statistics in Medicine}, 38:558-582.
#'
#' @importFrom randomForestSRC vimp
#'
#' @examples
#' ## ------------------------------------------------------------
#' ## classification example
#' ## ------------------------------------------------------------
#' ## -------- iris data
#' rfsrc_iris <- randomForestSRC::rfsrc(Species ~ .,
#'   data = iris,
#'   ntree = 50,
#'   importance = "permute"
#' )
#' gg_dta <- gg_vimp(rfsrc_iris)
#' plot(gg_dta)
#'
#' ## ------------------------------------------------------------
#' ## regression example
#' ## ------------------------------------------------------------
#'
#' ## -------- air quality data
#' rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ ., airquality,
#'   ntree = 50,
#'   importance = "permute"
#' )
#' gg_dta <- gg_vimp(rfsrc_airq)
#' plot(gg_dta)
#'
#'
#' ## -------- Boston data
#' if (requireNamespace("MASS", quietly = TRUE)) {
#'   data(Boston, package = "MASS")
#'   rfsrc_boston <- randomForestSRC::rfsrc(medv ~ ., Boston,
#'     ntree = 50,
#'     importance = "permute"
#'   )
#'   gg_dta <- gg_vimp(rfsrc_boston)
#'   plot(gg_dta)
#'
#'   ## importance = TRUE for permutation VIMP; without it randomForest stores
#'   ## only IncNodePurity, which is what you would be ranking (see Details).
#'   rf_boston <- randomForest::randomForest(medv ~ ., Boston,
#'     importance = TRUE
#'   )
#'   gg_dta <- gg_vimp(rf_boston)
#'   plot(gg_dta)
#' }
#'
#'
#' ## -------- mtcars data
#' rfsrc_mtcars <- randomForestSRC::rfsrc(mpg ~ .,
#'   data = mtcars,
#'   ntree = 50,
#'   importance = "permute"
#' )
#' gg_dta <- gg_vimp(rfsrc_mtcars)
#' plot(gg_dta)
#'
#' ## ------------------------------------------------------------
#' ## survival example
#' ## ------------------------------------------------------------
#'
#' ## -------- veteran data
#' data(veteran, package = "randomForestSRC")
#' rfsrc_veteran <- randomForestSRC::rfsrc(Surv(time, status) ~ .,
#'   data = veteran,
#'   ntree = 50,
#'   importance = "permute"
#' )
#'
#' gg_dta <- gg_vimp(rfsrc_veteran)
#' plot(gg_dta)
#'
#' ## -------- pbc data
#' @example inst/examples/pbc-setup.R
#' @examples
#'
#' # ========
#' # build the forest:
#' rfsrc_pbc <- randomForestSRC::rfsrc(
#'   Surv(years, status) ~ .,
#'   dta_train,
#'   ntree = 50,
#'   nsplit = 10,
#'   na.action = "na.impute",
#'   forest = TRUE,
#'   importance = "permute",
#'   save.memory = TRUE
#' )
#'
#' gg_dta <- gg_vimp(rfsrc_pbc)
#' plot(gg_dta)
#'
#' # Restrict to only the top 10.
#' gg_dta <- gg_vimp(rfsrc_pbc, nvar = 10)
#' plot(gg_dta)
#'
#' \donttest{
#' ## VIMP with 95% delete-d jackknife intervals from subsample()
#' rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ ., na.omit(airquality),
#'                                      ntree = 50, importance = TRUE)
#' smp_airq <- randomForestSRC::subsample(rfsrc_airq, B = 25,
#'                                        verbose = FALSE)
#' plot(gg_vimp(smp_airq))
#' }
#'
#' @aliases gg_vimp gg_vimp.rfsrc gg_vimp.randomForest
#' @aliases gg_vimp.randomForest.formula
#' @export
gg_vimp <- function(object, nvar, ...) {
  UseMethod("gg_vimp", object)
}

#' @export
gg_vimp.default <- function(object, nvar, ...) {
  stop("gg_vimp: expected an 'rfsrc' or 'randomForest' object; ",
       "got an object of class ", paste(class(object), collapse = "/"), ".",
       call. = FALSE)
}
#' @export
gg_vimp.rfsrc <- function(object, nvar, ...) {
  # A subsample() result is class (rfsrc, predict, <family>, subsample); its
  # $rf is the full forest. Extract that, then add the jackknife intervals.
  if (inherits(object, "subsample")) {
    return(.gg_vimp_subsample(object, nvar, ...))
  }

  .check_rfsrc_grow_or_predict(object)

  # If the forest was grown without importance, compute permutation VIMP now
  # via a separate vimp() call. vimp() itself defaults to anti-split VIMP, so
  # ask for "permute" explicitly.
  # A classification (or other multi-outcome) forest returns a matrix, one
  # column per class after "all"; sort() would flatten it and drop the
  # variable names, so sort only a vector, as the stored-importance branch
  # keeps the matrix whole.
  if (is.null(object$importance)) {
    warning("rfsrc object does not contain VIMP information. Computing ",
            "permutation VIMP with vimp(importance = \"permute\")...")
    imp <- randomForestSRC::vimp(object, importance = "permute")$importance
    vimp_type <- "permute"
    if (is.matrix(imp)) {
      gg_dta <- data.frame(imp)
    } else {
      gg_dta <- data.frame(sort(imp, decreasing = TRUE))
    }
  } else {
    gg_dta <- data.frame(object$importance)
    # rfsrc records the VIMP method it resolved (importance = TRUE becomes
    # "anti") on the forest.
    vimp_type <- object$forest$importance
  }

  # Single-outcome forests: $importance is a named vector, one-column df.
  # Rename the column and add a "vars" column with the variable names.
  if (ncol(gg_dta) == 1) {
    colnames(gg_dta) <- "VIMP"
    gg_dta$vars <- rownames(gg_dta)
    gg_dta <- gg_dta[order(gg_dta$VIMP, decreasing = TRUE), ]
  }

  # Clamp nvar to the number of available variables.
  if (missing(nvar)) {
    nvar <- nrow(gg_dta)
  }
  if (nvar > nrow(gg_dta)) {
    nvar <- nrow(gg_dta)
  }

  # Multi-class forests: $importance is a matrix (vars × classes).
  # Pivot to long form so each row is one (variable, class) combination.
  # Single-outcome frames land here too: the `vars` column added above makes
  # them two columns wide, and the pivot gives them set = "VIMP".
  if (ncol(gg_dta) > 1) {
    arg_set <- list(...)

    if (!is.null(arg_set$which.outcome)) {
      # Caller requested importance for one specific class only. Resolve the
      # request to a column name, then carry that name through to `set` below:
      # naming the measure is the whole point of the `set` column, and the
      # unfiltered pivot in the else branch already does it.
      if (!is.numeric(arg_set$which.outcome)) {
        # Look up by class name (column name).
        if (arg_set$which.outcome %in% colnames(gg_dta)) {
          which_col <- arg_set$which.outcome
        } else {
          stop(
            paste(
              "which.outcome naming is incorrect.",
              arg_set$which.outcome,
              "\nis not in",
              colnames(gg_dta)
            )
          )
        }
      } else {
        # Look up by integer index. rfsrc's $importance leads with an "all"
        # column, so the overall measure really is column 1 here.
        # which.outcome = 0  gives overall (across-class) importance, column 1
        # which.outcome = k  gives importance for class k, column k+1
        if (arg_set$which.outcome < 0) {
          stop("which.outcome must be a non-negative integer or a class name.")
        }
        if (arg_set$which.outcome < ncol(gg_dta)) {
          which_col <- colnames(gg_dta)[arg_set$which.outcome + 1]
        } else {
          stop(
            paste0(
              "which.outcome (", arg_set$which.outcome, ") is out of range. ",
              "Valid values are 0 (overall) to ", ncol(gg_dta) - 1,
              " (number of classes)."
            )
          )
        }
      }
      gg_v <- data.frame(vimp = sort(gg_dta[, which_col],
        decreasing = TRUE
      ))
      gg_v$vars <-
        rownames(gg_dta)[order(gg_dta[, which_col],
          decreasing = TRUE
        )]
      # Name the column after the measure it holds, not after the "vimp"
      # column the pivot below writes it into -- pivot_longer() takes `set`
      # from the source column name.
      colnames(gg_v)[1] <- which_col
      gg_dta <- gg_v
    } else {
      # No specific class requested: attach variable names and pivot. rfsrc's
      # importance matrix is in predictor order, so rank by the overall
      # measure (column 1, "all") before the nvar trim below keeps the top
      # nvar rather than the first nvar.
      gg_dta$vars <- rownames(gg_dta)
      gg_dta <- gg_dta[order(gg_dta[[1]], decreasing = TRUE), , drop = FALSE]
    }

    gg_dta <- gg_dta[seq_len(nvar), ]
    pivot_cols <-
      colnames(gg_dta)[-which(colnames(gg_dta) == "vars")]
    # Pivot from wide (one column per class) to long (one row per class-var pair).
    gg_dta <- tidyr::pivot_longer(
      gg_dta,
      tidyr::all_of(pivot_cols),
      names_to = "set",
      values_to = "vimp"
    )
    gg_dta <- gg_dta[order(gg_dta$vimp, decreasing = TRUE), ]
    gg_dta$vars <- factor(gg_dta$vars)
  }

  # Convert vars to an ordered factor (reversed so the most important variable
  # plots at the top of a horizontal bar chart after coord_flip).
  gg_dta$vars <-
    factor(gg_dta$vars, levels = rev(unique(gg_dta$vars)))

  # Flag variables with non-positive VIMP so the plot can color them
  # differently to indicate they do not improve (or actively hurt) predictions.
  # Use the actual VIMP column name: "vimp" after a multi-outcome pivot,
  # "VIMP" (uppercase) for single-outcome fits.
  vimp_col <- intersect(c("vimp", "VIMP"), colnames(gg_dta))[1]
  gg_dta$positive <- TRUE
  if (!is.na(vimp_col)) {
    gg_dta$positive[which(gg_dta[[vimp_col]] <= 0)] <- FALSE
  }

  class(gg_dta) <- c("gg_vimp", class(gg_dta))
  gg_dta <- .set_provenance(gg_dta, object)
  if (is.character(vimp_type) && length(vimp_type) == 1L) {
    attr(gg_dta, "vimp_type") <- vimp_type
  }
  invisible(gg_dta)
}

# Validate that the object is an rfsrc grow or predict result.
.check_rfsrc_grow_or_predict <- function(object) {
  if (sum(inherits(object, c("rfsrc", "grow"), TRUE) == c(1, 2)) != 2 &&
    sum(inherits(object, c("rfsrc", "predict"), TRUE) == c(1, 2)) != 2) {
    stop("This function only works for objects of class `(rfsrc, grow)' or
         '(rfsrc, predict)'.")
  }
  invisible(TRUE)
}

# gg_vimp() for a randomForestSRC::subsample() result: the full forest's VIMP,
# with the delete-d jackknife standard error, and a nominal 95% interval, on
# the overall measure. rfsrc gives no class-wise standard error, so class
# sets keep NA there.
.gg_vimp_subsample <- function(object, nvar, ...) {
  fit <- object$rf
  if (is.null(fit) || is.null(fit$importance)) {
    stop("gg_vimp: this subsample() result holds no forest importance. ",
         "Grow the forest with importance = TRUE (or \"anti\" or ",
         "\"permute\") before calling subsample().", call. = FALSE)
  }
  if (length(object$vmp) != 1L) {
    stop("gg_vimp: intervals for a multivariate forest's subsample() ",
         "result are not supported.", call. = FALSE)
  }
  se <- randomForestSRC::extract.subsample(object,
                                           standardize = FALSE)$se.jk.Z
  if (is.matrix(se)) {
    se <- stats::setNames(se[, 1], rownames(se))
  }

  gg_dta <- if (missing(nvar)) gg_vimp(fit, ...) else gg_vimp(fit, nvar, ...)

  overall <- as.character(gg_dta$set) %in% c("VIMP", "all")
  gg_dta$se <- NA_real_
  gg_dta$se[overall] <- unname(se[as.character(gg_dta$vars[overall])])
  vimp_col <- intersect(c("vimp", "VIMP"), colnames(gg_dta))[1]
  z <- stats::qnorm(0.975)
  gg_dta$lower <- gg_dta[[vimp_col]] - z * gg_dta$se
  gg_dta$upper <- gg_dta[[vimp_col]] + z * gg_dta$se
  # subsample() computes importance for a forest grown without it but leaves
  # the forest's method at "none"; the method used is then not recorded.
  if (identical(attr(gg_dta, "vimp_type"), "none")) {
    attr(gg_dta, "vimp_type") <- NULL
  }
  gg_dta
}

# Resolve a which.outcome request against the columns of a randomForest
# importance frame, returning the name of the column it selects. Both the
# name and the index form resolve to a name, which then labels the measure in
# `set` once the caller pivots.
#
# randomForest's importance matrix has no overall-first column: it runs one
# permutation column per class, then MeanDecreaseAccuracy (the overall
# permutation measure). rfsrc leads with an "all" column instead, so
# gg_vimp.rfsrc's index arithmetic -- 0 for column 1, k for column k + 1 --
# does not carry over here: applied to a randomForest fit it hands back the
# first class for 0 and shifts every class by one.
#   which.outcome = 0 gives overall (MeanDecreaseAccuracy)
#   which.outcome = k gives class k
# A fit grown with importance = FALSE keeps no MeanDecreaseAccuracy column;
# its sole surviving measure is the overall one by default.
.rf_which_outcome_col <- function(gg_dta, which_outcome) {
  if (!is.numeric(which_outcome)) {
    if (!which_outcome %in% colnames(gg_dta)) {
      stop(
        paste(
          "which.outcome naming is incorrect.",
          which_outcome,
          "\nis not in",
          colnames(gg_dta)
        )
      )
    }
    return(which_outcome)
  }

  if (which_outcome < 0) {
    stop("which.outcome must be a non-negative integer or a class name.")
  }

  measures <- setdiff(colnames(gg_dta), "vars")
  classes <- setdiff(measures, "MeanDecreaseAccuracy")

  if (which_outcome == 0) {
    if ("MeanDecreaseAccuracy" %in% measures) {
      return("MeanDecreaseAccuracy")
    }
    return(measures[1])
  }

  if (which_outcome > length(classes)) {
    stop(
      paste0(
        "which.outcome (", which_outcome, ") is out of range. ",
        "Valid values are 0 (overall) to ", length(classes),
        " (number of classes)."
      )
    )
  }
  classes[which_outcome]
}

#' @export
gg_vimp.randomForest <- function(object, nvar, ...) {
  ## Check that the input object is of the correct type.
  if (!inherits(object, "randomForest")) {
    stop(
      paste(
        "This function only works for Forests grown",
        "with the randomForest package."
      )
    )
  }

  ### set importance to NA if it is NULL
  if (is.null(object$importance)) {
    importance_est <- tryCatch(
      randomForest::importance(object, scale = FALSE),
      error = function(e) NULL
    )
    if (is.null(importance_est)) {
      vars <- object$forest$xvar.names
      if (is.null(vars)) {
        training_info <- .rf_recover_model_frame(object) # nolint: object_usage_linter
        if (!is.null(training_info)) {
          vars <- setdiff(colnames(training_info$model_frame), training_info$response_name)
        }
      }
      if (is.null(vars)) {
        stop(
          "Variable importance is unavailable for this randomForest object and ",
          "training predictors cannot be recovered."
        )
      }
      warning(
        "randomForest object does not contain importance information. Returning NA values."
      )
      placeholder <- data.frame(
        vimp = rep(NA_real_, length(vars)),
        vars = vars
      )
      placeholder$vars <- factor(placeholder$vars, levels = rev(unique(placeholder$vars)))
      placeholder$positive <- FALSE
      class(placeholder) <- c("gg_vimp", class(placeholder))
      return(placeholder)
    }
    gg_dta <- data.frame(importance_est)
  } else {
    gg_dta <- data.frame(object$importance)
  }
  # Drop the node-impurity measure up front, for the same reason the
  # single-outcome branch below keeps only one measure: impurity is not a
  # permutation quantity and runs orders of magnitude larger, so it cannot
  # share a ranking with the permutation measures. Classification skips that
  # branch entirely (its importance matrix is wider than 2 columns), which
  # left MeanDecreaseGini as the sole survivor of the pivot. What remains for
  # a classification fit is the per-class columns plus MeanDecreaseAccuracy --
  # all permutation measures, mutually commensurable, and the direct analogue
  # of the all/<class> columns gg_vimp.rfsrc pivots together. Forests grown
  # with importance = FALSE store impurity alone, so keep it in that case.
  impurity <- c("IncNodePurity", "MeanDecreaseGini")
  measures <- setdiff(colnames(gg_dta), impurity)
  if (length(measures) > 0) {
    gg_dta <- gg_dta[, measures, drop = FALSE]
  }

  if (ncol(gg_dta) < 3) {
    gg_dta$vars <- rownames(gg_dta)
    colnames(gg_dta)[which(colnames(gg_dta) == "X.IncMSE")] <-
      "vimp"
    if ("vimp" %in% colnames(gg_dta)) {
      gg_dta <- gg_dta[order(gg_dta$vimp, decreasing = TRUE), ]
    } else {
      cn <- colnames(gg_dta)[1]
      gg_dta <-
        gg_dta[order(gg_dta[, cn], decreasing = TRUE), ]
      # Ensure a canonical "vimp" column exists so the positive-flag logic and
      # plot.gg_vimp both work regardless of what randomForest named the column.
      colnames(gg_dta)[1] <- "vimp"
    }
    # With importance = TRUE, randomForest stores a node-impurity measure
    # (IncNodePurity / MeanDecreaseGini) alongside the permutation one, and the
    # multiclass pivot below would stack both into `vimp` and rank them
    # together. They are not commensurable -- node purity runs in the thousands
    # where %IncMSE runs in the tens -- so the impurity rows would sweep the top
    # of the ranking and the permutation values the caller asked for would be
    # truncated away entirely. Keep only the measure chosen above.
    gg_dta <- gg_dta[, c("vimp", "vars"), drop = FALSE]
  }
  if (missing(nvar)) {
    nvar <- nrow(gg_dta)
  }
  if (nvar > nrow(gg_dta)) {
    nvar <- nrow(gg_dta)
  }

  # Handle multiclass importance
  if (ncol(gg_dta) > 1) {
    # Classification...
    arg_set <- list(...)

    if (!is.null(arg_set$which.outcome)) {
      which_col <- .rf_which_outcome_col(gg_dta, arg_set$which.outcome)
      gg_v <- data.frame(vimp = sort(gg_dta[, which_col],
        decreasing = TRUE
      ))
      gg_v$vars <-
        rownames(gg_dta)[order(gg_dta[, which_col],
          decreasing = TRUE
        )]
      # Name the column after the measure it holds, not after the "vimp"
      # column the pivot below writes it into -- pivot_longer() takes `set`
      # from the source column name.
      colnames(gg_v)[1] <- which_col
      gg_dta <- gg_v
    } else {
      gg_dta$vars <- rownames(gg_dta)
      # Rank before trimming. randomForest hands back $importance in
      # model-matrix order, so the frame reaching here is unsorted, and the
      # sort below runs after the pivot -- too late to decide which variables
      # survive. Trimming now without ordering would keep the first nvar
      # variables and hence, on iris, the two *least* important ones. Rank on
      # the overall permutation measure where the fit has one; a single-measure
      # frame has only the one column to rank on.
      primary <- colnames(gg_dta)[1]
      if ("MeanDecreaseAccuracy" %in% colnames(gg_dta)) {
        primary <- "MeanDecreaseAccuracy"
      }
      gg_dta <- gg_dta[order(gg_dta[[primary]], decreasing = TRUE), ,
        drop = FALSE
      ]
    }

    # Trim while the frame is still one row per variable: nvar counts
    # variables, so truncating the pivoted frame would instead lop whole
    # measures off the end of the ranking. gg_vimp.rfsrc trims here too.
    gg_dta <- gg_dta[seq_len(nvar), , drop = FALSE]

    pivot_cols <-
      colnames(gg_dta)[-which(colnames(gg_dta) == "vars")]
    gg_dta <- tidyr::pivot_longer(
      gg_dta,
      tidyr::all_of(pivot_cols),
      names_to = "set",
      values_to = "vimp"
    )
    gg_dta <- gg_dta[order(gg_dta$vimp, decreasing = TRUE), ]
    gg_dta$vars <- factor(gg_dta$vars)
  }

  gg_dta$vars <-
    factor(gg_dta$vars, levels = rev(unique(gg_dta$vars)))
  gg_dta$positive <- TRUE
  gg_dta$positive[which(gg_dta$vimp <= 0)] <- FALSE

  class(gg_dta) <- c("gg_vimp", class(gg_dta))
  gg_dta <- .set_provenance(gg_dta, object)
  invisible(gg_dta)
}
