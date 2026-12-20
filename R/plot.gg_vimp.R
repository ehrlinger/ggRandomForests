####**********************************************************************
####**********************************************************************
####
####  ----------------------------------------------------------------
####  Written by:
####  ----------------------------------------------------------------
####    John Ehrlinger, Ph.D.
####
####    email:  john.ehrlinger@gmail.com
####    URL:    https://github.com/ehrlinger/ggRandomForests
####  ----------------------------------------------------------------
####
####**********************************************************************
####**********************************************************************
#' Plot a \code{\link{gg_vimp}} object, extracted variable importance of a
#' \code{\link[randomForestSRC]{rfsrc}} object
#'
#' Draws a horizontal bar chart of the VIMP scores extracted by
#' \code{\link{gg_vimp}}.  Each bar represents one predictor; bar length is
#' proportional to its VIMP: for permutation VIMP, the average rise in OOB
#' prediction error when that predictor's OOB values are randomly shuffled
#' (an \code{rfsrc} fit grown with \code{importance = TRUE} stores anti-split
#' VIMP instead; see \code{\link{gg_vimp}}).  Predictors
#' are sorted in descending order of importance so the most influential
#' variables appear at the top.
#'
#' Bars are colored by the \code{positive} flag: blue (\code{"steelblue"})
#' for positive VIMP and red (\code{"firebrick"}) for VIMP at or below zero,
#' which flags predictors that \emph{hurt} OOB accuracy when their signal is
#' removed, usually a sign of collinearity or a very noisy variable.  In a
#' well-behaved forest most bars are positive; the legend is drawn only when
#' both signs are present.  Add your own \code{scale_fill_manual()} (with
#' \code{aesthetics = c("fill", "colour")}) to change the colors.
#'
#' When \code{x} carries \code{lower} and \code{upper} columns, as
#' \code{\link{gg_vimp}} returns for a
#' \code{\link[randomForestSRC]{subsample}} result, each bar gets an error
#' bar for its 95\% delete-d jackknife interval.  With \code{relative = TRUE}
#' the interval is scaled with the bar.
#'
#' @param x \code{\link{gg_vimp}} object created from a
#' \code{\link[randomForestSRC]{rfsrc}} object
#' @param relative If \code{TRUE}, plot relative VIMP: each variable's VIMP
#'   divided by the largest VIMP in its \code{set}, so the top variable reads
#'   1 (for classification, the top variable within each class).  A set with
#'   no positive VIMP is divided by its largest absolute VIMP instead, and an
#'   all-zero set stays at zero.  Defaults to \code{FALSE}, raw VIMP.
#' @param lbls \emph{Deprecated} as of v4.0.0; use \code{labels}.  A named
#'   character vector of alternative variable labels.
#' @param labels Optional variable labels for the variable axis.  One of: a named
#'   character vector (\code{c(bpd_last = "BP Diastole")}); a labelled data frame,
#'   whose \code{attr(col, "label")} values are read; or a two-column
#'   \code{key}/\code{label} data frame.  Variables with no label keep their raw
#'   name.  Defaults to \code{NULL} (raw names).
#' @param ... optional arguments passed to gg_vimp if necessary
#'
#' @return \code{ggplot} object
#'
#' @seealso \code{\link{gg_vimp}}
#'
#' @references
#' Breiman L. (2001). Random forests, Machine Learning, 45:5-32.
#'
#' Ishwaran H. and Kogalur U.B. (2007). Random survival forests for
#' R, Rnews, 7(2):25-31.
#'
#' Ishwaran H, Kogalur U (2026). Fast Unified Random Forests for Survival,
#' Regression, and Classification (RF-SRC). R package version 3.6.2.
#' \url{https://cran.r-project.org/package=randomForestSRC}
#'
#' @examples
#' ## ------------------------------------------------------------
#' ## classification example
#' ## ------------------------------------------------------------
#' ## -------- iris data
#' rfsrc_iris <- randomForestSRC::rfsrc(Species ~ ., data = iris, ntree = 50)
#' gg_dta <- gg_vimp(rfsrc_iris)
#' plot(gg_dta)
#'
#' ## ------------------------------------------------------------
#' ## regression example
#' ## ------------------------------------------------------------
#' ## -------- air quality data
#' rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ ., airquality, ntree = 50)
#' gg_dta <- gg_vimp(rfsrc_airq)
#' plot(gg_dta)
#'
#'
#' @export
plot.gg_vimp <- function(x, relative = FALSE, lbls, labels = NULL, ...) {
  gg_dta <- x

  # Accept raw rfsrc / randomForest objects and compute VIMP on the fly
  if (!inherits(gg_dta, "gg_vimp")) {
    gg_dta <- gg_vimp(gg_dta, ...)
  }

  # Capture extra args so we can inspect nvar.
  arg_set <- list(...)

  # Use "vimp" as the bar-height column when it exists; fall back to the
  # first column name for objects that store a renamed importance measure.
  msr <- "vimp"
  if (!msr %in% colnames(gg_dta)) {
    msr <- colnames(gg_dta)[1]
  }

  # relative = TRUE rescales each bar to a fraction of the largest VIMP in its
  # set (per class for multi-outcome fits). gg_vimp() does not return a
  # relative column, so it is computed here, before the nvar trim, so that a
  # set's largest VIMP counts even when its variable is trimmed away.
  if (isTRUE(relative)) {
    grp <- if (is.null(gg_dta$set)) {
      rep("all", nrow(gg_dta))
    } else {
      as.character(gg_dta$set)
    }
    # A set with no positive VIMP has no top variable to scale to: fall back
    # to its largest magnitude so bars keep their sign, and leave an all-zero
    # set at zero rather than divide by zero.
    top <- tapply(gg_dta[[msr]], grp, function(v) {
      v <- v[is.finite(v)]
      if (length(v) == 0L) return(NA_real_)
      top_v <- max(v)
      if (top_v <= 0) top_v <- max(abs(v))
      if (top_v == 0) 1 else top_v
    })
    gg_dta$rel_vimp <- gg_dta[[msr]] / unname(top[grp])
    # Any jackknife interval scales with its bar.
    ci_cols <- intersect(c("lower", "upper"), colnames(gg_dta))
    gg_dta[ci_cols] <- lapply(gg_dta[ci_cols], `/`, unname(top[grp]))
    msr <- "rel_vimp"
  }

  # Optionally restrict to the top-nvar most important variables. gg_vimp
  # already sorts by descending VIMP, so keep the first nvar variables. Trim
  # by variable, not by row: a multi-outcome frame has one row per variable
  # and class, so a row trim would drop whole class panels.
  if (!is.null(arg_set$nvar)) {
    if (is.numeric(arg_set$nvar) && arg_set$nvar > 1) {
      vars_ord <- unique(as.character(gg_dta$vars))
      if (arg_set$nvar < length(vars_ord)) {
        keep <- vars_ord[seq_len(arg_set$nvar)]
        gg_dta <- gg_dta[as.character(gg_dta$vars) %in% keep, ]
      }
    }
  }

  gg_plt <- ggplot2::ggplot(gg_dta)

  # Always map both `fill` and `color` to `positive` -- this gives filled bars
  # (rather than hollow outlines) and ensures the function-level
  # `labs(fill = ..., color = ...)` below applies cleanly. When `positive` has
  # only one level (all VIMPs positive, the common case for well-behaved
  # forests), the bars simply render in a single color and the legend is
  # dropped below; when both signs are present, the two-row legend
  # distinguishes positive from negative VIMP.
  #
  # Both aesthetics share the same legend title ("VIMP > 0") so ggplot
  # collapses what would otherwise be two legends -- one for fill and one
  # titled with the column name "positive" -- into a single merged legend.
  legend_title <- "VIMP > 0"
  gg_plt <- gg_plt +
    ggplot2::geom_bar(
      ggplot2::aes(
        y    = .data[[msr]],
        x    = .data$vars,
        fill = .data$positive,
        color = .data$positive
      ),
      stat = "identity",
      width = .5,
    )
  gg_plt <- gg_plt + .vimp_interval_layer(gg_dta) + .vimp_sign_scale(gg_dta)

  # Set both legends' titles to the same string so ggplot merges them.
  # Users can override with their own labs() call after the fact.
  gg_plt <- gg_plt +
    ggplot2::labs(x = "", y = msr,
                  fill = legend_title, color = legend_title)

  ## 'lbls' is deprecated in favour of 'labels' (v4.0.0).  The old argument took
  ## a named character vector only, and silently did nothing unless at least as
  ## many labels as variables were supplied; 'labels' honours a partial lookup
  ## and falls back per variable.
  if (!missing(lbls)) {
    if (!is.null(labels)) {
      stop("plot.gg_vimp: supply either 'lbls' or 'labels', not both. ",
           "'lbls' is deprecated; use 'labels'.", call. = FALSE)
    }
    warning("plot.gg_vimp: 'lbls' is deprecated and will be removed in a ",
            "future release; use 'labels' instead.", call. = FALSE)
    labels <- lbls
  }

  lab_lookup <- .forest_labels(labels)
  if (!is.null(lab_lookup)) {
    gg_plt <- gg_plt +
      ggplot2::scale_x_discrete(
        labels = function(v) .apply_forest_labels(v, lab_lookup)
      )
  }

  # Flip coordinates so variable names appear on the y-axis (horizontal bars
  # are easier to read when there are many variables).  If gg_vimp contains
  # a "set" column (comparison VIMP across two forests), facet by set.
  if (is.null(gg_dta$set) || length(unique(gg_dta$set)) < 2) {
    gg_plt <- gg_plt +
      ggplot2::coord_flip()
  } else {
    gg_plt <- gg_plt +
      ggplot2::coord_flip() +
      ggplot2::facet_grid(~set)
  }

  return(gg_plt)
}

# 95% delete-d jackknife intervals, present when gg_vimp() read a subsample()
# result. Class-wise sets have no interval (NA) and get no bar.
.vimp_interval_layer <- function(gg_dta) {
  if (!all(c("lower", "upper") %in% colnames(gg_dta)) ||
      all(is.na(gg_dta$lower))) {
    return(NULL)
  }
  ggplot2::geom_errorbar(
    ggplot2::aes(x = .data$vars, ymin = .data$lower, ymax = .data$upper),
    data = gg_dta[!is.na(gg_dta$lower), , drop = FALSE],
    width = 0.3,
    color = "grey30"
  )
}

# Blue for positive VIMP, red for zero or negative. A one-entry legend says
# nothing, so it is drawn only when both signs are present.
.vimp_sign_scale <- function(gg_dta) {
  both_signs <- length(unique(stats::na.omit(gg_dta$positive))) > 1
  ggplot2::scale_fill_manual(
    values = c("TRUE" = "steelblue", "FALSE" = "firebrick"),
    aesthetics = c("fill", "colour"),
    guide = if (both_signs) "legend" else "none"
  )
}
