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
#' Plot a \code{\link{gg_error}} object
#'
#' A plot of the cumulative OOB error rates of the random forest as a
#' function of number of trees.
#'
#' @param x A \code{\link{gg_error}} object created from either a
#'   \code{\link[randomForestSRC]{rfsrc}} or a
#'   \code{\link[randomForest]{randomForest}} object.  A raw forest object
#'   may also be supplied and will be passed through \code{\link{gg_error}}
#'   automatically before plotting.
#' @param min_trees Draw the curve from this number of trees on.  The error
#'   of the first few trees rests on few out-of-bag cases and swings widely,
#'   and that swing sets the y-axis; starting at, say, 25 trees shows the
#'   convergence that matters.  Defaults to \code{1}, the whole curve.
#' @param ... Extra arguments forwarded to the underlying \code{ggplot2}
#'   geometry calls (e.g. \code{size}, \code{linetype}).
#'
#' @return A \code{ggplot} object with \code{ntree} on the x-axis and
#'   OOB error rate on the y-axis.  Single-outcome forests (regression,
#'   survival) produce a single line; multi-outcome forests (classification)
#'   produce one colored line per class.
#'
#' @details The gg_error plot tracks the convergence of the
#' randomForest. It reproduces the error plot
#' from the \code{\link[randomForestSRC]{plot.rfsrc}} function.
#'
#' @seealso \code{\link{gg_error}} \code{\link[randomForestSRC]{rfsrc}}
#'  \code{\link[randomForestSRC]{plot.rfsrc}}
#'
#' @references
#' Breiman L. (2001). Random forests, Machine Learning, 45:5-32.
#'
#' Ishwaran H. and Kogalur U.B. (2007). Random survival forests for R, Rnews,
#' 7(2):25-31.
#'
#' Ishwaran H, Kogalur U (2026). Fast Unified Random Forests for Survival,
#' Regression, and Classification (RF-SRC). R package version 3.6.2.
#' \url{https://cran.r-project.org/package=randomForestSRC}
#'
#' @examples
#' ## Examples from RFSRC package...
#' ## ------------------------------------------------------------
#' ## classification example
#' ## ------------------------------------------------------------
#' ## ------------- iris data
#' ## You can build a randomForest
#' rfsrc_iris <- randomForestSRC::rfsrc(Species ~ ., data = iris,
#'   ntree = 100,
#'   forest = TRUE,
#'   importance = TRUE,
#'   tree.err = TRUE,
#'   block.size = 1,
#'   save.memory = TRUE)
#'
#' # Get a data.frame containing error rates
#' gg_dta <- gg_error(rfsrc_iris)
#'
#' # Plot the gg_error object
#' plot(gg_dta)
#' # Start the curve at 25 trees, past the noisy first few
#' plot(gg_dta, min_trees = 25)
#'
#' ## RandomForest example
#' rf_iris <- randomForest::randomForest(Species ~ .,
#'   data = iris,
#'   forest = TRUE,
#'   importance = TRUE,
#'   tree.err = TRUE,
#'   save.memory = TRUE
#' )
#' gg_dta <- gg_error(rf_iris)
#' plot(gg_dta)
#'
#' gg_dta <- gg_error(rf_iris, training = TRUE)
#' plot(gg_dta)
#' ## ------------------------------------------------------------
#' ## Regression example
#' ## ------------------------------------------------------------
#' ## ------------- airq data
#' rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ .,
#'   data = airquality,
#'   ntree = 100,
#'   na.action = "na.impute",
#'   forest = TRUE,
#'   importance = TRUE,
#'   tree.err = TRUE,
#'   save.memory = TRUE
#' )
#'
#' # Get a data.frame containing error rates
#' gg_dta <- gg_error(rfsrc_airq)
#'
#' # Plot the gg_error object
#' plot(gg_dta)
#'
#'
#' ## ------------- Boston data
#' if (requireNamespace("MASS", quietly = TRUE)) {
#'   data(Boston, package = "MASS")
#'   Boston$chas <- as.logical(Boston$chas)
#'   rfsrc_boston <- randomForestSRC::rfsrc(medv ~ .,
#'     data = Boston,
#'     ntree = 100,
#'     forest = TRUE,
#'     importance = TRUE,
#'     tree.err = TRUE,
#'     save.memory = TRUE
#'   )
#'
#'   # Get a data.frame containing error rates
#'   gg_dta <- gg_error(rfsrc_boston)
#'
#'   # Plot the gg_error object
#'   plot(gg_dta)
#' }
#'
#' ## ------------- mtcars data
#' rfsrc_mtcars <- randomForestSRC::rfsrc(mpg ~ ., data = mtcars,
#'   ntree = 100,
#'   importance = TRUE,
#'   save.memory = TRUE,
#'   forest = TRUE,
#'   tree.err = TRUE)
#'
#' # Get a data.frame containing error rates
#' gg_dta<- gg_error(rfsrc_mtcars)
#'
#' # Plot the gg_error object
#' plot(gg_dta)
#'
#'
#' ## ------------------------------------------------------------
#' ## Survival example
#' ## ------------------------------------------------------------
#' ## ------------- veteran data
#' ## randomized trial of two treatment regimens for lung cancer
#' data(veteran, package = "randomForestSRC")
#' rfsrc_veteran <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
#'                        ntree = 100, tree.err = TRUE)
#'
#' gg_dta <- gg_error(rfsrc_veteran)
#' plot(gg_dta)
#'
#' ## ------------- pbc data
#' @example inst/examples/pbc-setup.R
#' @examples
#'
#' #========
#' # build the forest:
#' rfsrc_pbc <- randomForestSRC::rfsrc(
#'   Surv(years, status) ~ .,
#'  dta_train,
#'  ntree = 100,
#'  nsplit = 10,
#'  na.action = "na.impute",
#'  tree.err = TRUE,
#'  forest = TRUE,
#'  importance = TRUE,
#'  save.memory = TRUE
#' )
#'
#'
#' gg_dta <- gg_error(rfsrc_pbc)
#' plot(gg_dta)
#'
#' @importFrom ggplot2 ggplot geom_line theme labs
#' @importFrom tidyr pivot_longer
#' @export
plot.gg_error <- function(x, min_trees = 1, ...) {
  gg_dta <- x

  # Accept a raw rfsrc object and extract error rates on the fly
  if (inherits(gg_dta, "rfsrc")) {
    gg_dta <- gg_error(gg_dta)
  }

  if (!inherits(gg_dta, "gg_error")) {
    stop("Incorrect object type: Expects a gg_error object")
  }
  gg_dta <- .from_min_trees(gg_dta, min_trees)

  # Use points instead of lines when there is only one non-NA row (e.g. a
  # forest built with a single tree, or one where only ntree=1 has an error
  # rate recorded).  A line plot with one point renders nothing visible.
  # Count per line: a row may be missing one column (a train curve recorded
  # only at the last tree) while the other lines have many points.
  err_cols <- gg_dta[, setdiff(colnames(gg_dta), "ntree"), drop = FALSE]
  point <- max(colSums(!is.na(err_cols))) < 2

  multi_outcome <- ncol(gg_dta) > 2
  if (multi_outcome) {
    # Multi-outcome (classification): gg_error has one column per class plus
    # the "ntree" column.  Pivot to long form so we can color by outcome.
    gg_dta <- tidyr::pivot_longer(gg_dta, -"ntree", names_to = "variable", values_to = "value")
    gg_plt <-
      ggplot2::ggplot(na.omit(gg_dta),
                      ggplot2::aes(x = .data[["ntree"]], y = .data[["value"]],
                                   col = .data[["variable"]]))
  } else {
    # Single-outcome (regression / survival): gg_error has columns "ntree"
    # and "error".  Map directly without reshaping.
    gg_plt <-
      ggplot2::ggplot(na.omit(gg_dta), ggplot2::aes(x = .data[["ntree"]],
                                                    y = .data[["error"]]))
  }

  # Build the labs() once with the color label only mapped on the
  # multi-outcome / classification path (avoids the "Ignoring unknown
  # labels: color Outcome" warning on the single-outcome path where no
  # color aesthetic is mapped). #82.
  err_labs <- if (multi_outcome) {
    ggplot2::labs(x = "Number of Trees", y = "OOB Error Rate",
                  color = "Outcome")
  } else {
    ggplot2::labs(x = "Number of Trees", y = "OOB Error Rate")
  }
  if (point) {
    gg_plt <- gg_plt + ggplot2::geom_point() + err_labs
  } else {
    gg_plt <- gg_plt + ggplot2::geom_line() + err_labs
  }

  # Hide the legend when there is only a single outcome variable: the color
  # key adds no information and clutters the plot.  For single-outcome forests
  # (regression / survival) the data is never gathered, so there is no
  # "variable" column; suppress the legend unconditionally in that case.
  if (!"variable" %in% names(gg_dta) ||
      length(unique(gg_dta$variable)) <= 1) {
    gg_plt <- gg_plt + ggplot2::theme(legend.position = "none")
  }
  return(gg_plt)
}

# Keep the trees from min_trees on; plot.gg_error()'s min_trees argument.
.from_min_trees <- function(gg_dta, min_trees) {
  if (!is.numeric(min_trees) || length(min_trees) != 1L ||
      is.na(min_trees) || min_trees < 1) {
    stop("plot.gg_error: 'min_trees' must be a single number of at least 1.",
         call. = FALSE)
  }
  if (min_trees > 1) {
    gg_dta <- gg_dta[gg_dta$ntree >= min_trees, , drop = FALSE]
    if (nrow(gg_dta) == 0L) {
      stop("plot.gg_error: no error is recorded at or after ",
           min_trees, " trees.", call. = FALSE)
    }
  }
  gg_dta
}
