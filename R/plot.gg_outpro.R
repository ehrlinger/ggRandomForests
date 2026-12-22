####**********************************************************************
####  plot.gg_outpro: ranked-elbow + density plot for outpro scores.
####**********************************************************************

#' Plot varPro out-of-distribution scores
#'
#' Renders a \code{gg_outpro} object as a ranked elbow (cases sorted from most
#' to least like the training data), a density of the scores, or both
#' side-by-side. The score is \code{percentile} when the object was built with
#' a \code{null} reference, and \code{distance} otherwise.
#'
#' @section Reading the distance:
#' On the distance scale, look for where the elbow bends. A curve that runs
#' flat and then climbs steeply at the right has a few cases a long way from
#' the training data. The density shows the same thing as a long right tail.
#'
#' @section Reading the percentile:
#' On the percentile scale there is a known picture to compare against. When
#' the scored cases look like the reference, their percentiles spread evenly
#' over 0 to 1, so the elbow is close to a straight diagonal and the density
#' is roughly flat. When they do not, the scores pile up near 1. For training
#' cases scored against their own reference the diagonal is guaranteed, so plot
#' those without \code{null}.
#'
#' @section Comparing cohorts:
#' Give each \code{\link{gg_outpro}} result a \code{method} label column, bind
#' them, and both panels color by it:
#' \preformatted{
#' a$method <- "train"
#' b$method <- "new"
#' plot(rbind(a, b))
#' }
#' Add the column with \code{$}, as here. \code{cbind()} returns a plain
#' \code{data.frame}, and \code{plot()} then misses this method.
#'
#' Percentiles are drawn only when every scored case has one. Raw distances
#' are comparable only between calls that used the same fit and settings.
#'
#' @param x A \code{gg_outpro} object from \code{\link{gg_outpro}}.
#' @param panel One of \code{"both"} (default: a \code{patchwork} of
#'   elbow + density), \code{"elbow"}, or \code{"density"} (each returns a
#'   single \code{ggplot}).
#' @param threshold Numeric, or \code{NULL} (default). If set, draws a dashed
#'   reference line at that value on the plotted scale: in \code{[0, 1]} when
#'   percentiles are drawn, zero or more when distances are.
#' @param ... Currently unused.
#'
#' @return A \code{ggplot} (single panel) or a \code{patchwork}
#'   (\code{panel = "both"}).
#'
#' @seealso \code{\link{gg_outpro}}, \code{\link{plot.gg_isopro}}
#'
#' @examplesIf interactive() || identical(Sys.getenv("IN_PKGDOWN"), "true")
#' set.seed(42)
#' vp <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 50)
#' gg <- gg_outpro(varPro::outpro(vp))
#' plot(gg)
#' plot(gg, panel = "elbow", threshold = 0.3)
#' @export
plot.gg_outpro <- function(x,
                           panel     = c("both", "elbow", "density"),
                           threshold = NULL,
                           ...) {
  panel <- match.arg(panel)

  scored  <- !is.na(x$distance)
  use_pct <- any(scored) && !anyNA(x$percentile[scored])
  x$score <- if (use_pct) x$percentile else x$distance
  label   <- if (use_pct) "Percentile of reference distances" else "Distance from training data"

  if (!is.null(threshold)) {
    threshold <- .check_threshold_arg(threshold, "threshold", 0,
                                      if (use_pct) 1 else Inf,
                                      closed_hi = use_pct)
  }

  elbow   <- .gg_outpro_elbow(x, label, threshold)
  density <- .gg_outpro_density(x, label, threshold)
  if (use_pct) {
    # The full 0 to 1 axis, so the diagonal and the pile-up near 1 are visible.
    elbow   <- elbow + ggplot2::scale_y_continuous(limits = c(0, 1))
    density <- density + ggplot2::scale_x_continuous(limits = c(0, 1))
  }

  if (panel == "elbow")   return(elbow)
  if (panel == "density") return(density)

  patchwork::wrap_plots(elbow, density, nrow = 1)
}

# Rank-ordered elbow panel; ranks run within `method` when it is present.
.gg_outpro_elbow <- function(x, label, threshold) {
  has_method <- "method" %in% names(x)
  group  <- if (has_method) x$method else rep(1L, nrow(x))
  x$rank <- stats::ave(x$score, group,
                       FUN = function(v) rank(v, ties.method = "first"))

  mapping <- if (has_method) {
    ggplot2::aes(x = .data$rank, y = .data$score, color = .data$method)
  } else {
    ggplot2::aes(x = .data$rank, y = .data$score)
  }
  p <- ggplot2::ggplot(x, mapping) +
    ggplot2::geom_line() +
    ggplot2::labs(x = "Case rank", y = label)

  if (!is.null(threshold)) {
    p <- p + ggplot2::geom_hline(yintercept = threshold, linetype = "dashed",
                                 color = "red", linewidth = 0.4)
  }
  p
}

# Score-density panel.
.gg_outpro_density <- function(x, label, threshold) {
  has_method <- "method" %in% names(x)
  mapping <- if (has_method) {
    ggplot2::aes(x = .data$score, fill = .data$method)
  } else {
    ggplot2::aes(x = .data$score)
  }
  p <- ggplot2::ggplot(x, mapping) +
    ggplot2::geom_density(alpha = if (has_method) 0.4 else 1) +
    ggplot2::labs(x = label, y = "Density")

  if (!is.null(threshold)) {
    p <- p + ggplot2::geom_vline(xintercept = threshold, linetype = "dashed",
                                 color = "red", linewidth = 0.4)
  }
  p
}
