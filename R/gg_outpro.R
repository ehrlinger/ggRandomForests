####**********************************************************************
####  gg_outpro: tidy extractor for varPro::outpro out-of-distribution scores.
####
####  varPro::outpro() returns an unclassed list, and outpro.null() returns the
####  same list plus $cdf and $quantile. With no class to dispatch on, the
####  work sits in the "list" method and .check_outpro() vets the structure.
####**********************************************************************

#' Tidy data from varPro out-of-distribution scores
#'
#' Pulls the per-case distances out of a \code{\link[varPro]{outpro}} result,
#' and, when you also hand it the matching \code{\link[varPro]{outpro.null}}
#' reference, places each distance on a percentile scale.
#'
#' @section What outpro is doing:
#' A forest will give a prediction for any case you drop down it, including
#' one that looks nothing like the data it was grown on. It gives no warning
#' when it does. \code{\link[varPro]{outpro}} asks how far a case sits from
#' the training data: by default it finds the case's nearest training
#' neighbors and averages the distances to them, with each predictor
#' standardized and weighted by its varPro importance. A small distance means
#' the forest has seen cases like this one. A large distance means it is
#' reaching.
#'
#' A distance has no natural units, so on its own it only ranks.
#' \code{\link[varPro]{outpro.null}} supplies the ruler: it scores a reference
#' sample and keeps the empirical distribution of those distances. A
#' \code{percentile} of 0.99 says that 99 percent of the reference distances
#' are no larger than this one.
#'
#' To use the training cases as the reference, leave \code{nulldata} out.
#' Then no case counts as its own neighbor. If you pass the training data as
#' \code{nulldata}, each case matches itself at distance zero, the reference
#' distances shrink, and the percentiles of new cases come out too high. Keep
#' \code{nulldata} for typical cases the forest was not trained on.
#'
#' @section Which variables the distance looks at:
#' The variables come from the \code{varpro} fit. With the default
#' \code{reduce = TRUE}, \code{outpro} uses only the variables that were
#' selected as important for the outcome, weighted by that importance (when
#' fewer than two pass its cutoff, it falls back to every variable in the
#' importance table). varPro squares the importance to get the weight, so in
#' the default distance a variable with half the importance counts a quarter
#' as much. A case can be very unusual on a variable the outcome does not
#' depend on and still get a small distance. To measure the distance on every
#' variable in the forest, or on a set you name, set \code{reduce} in the
#' \code{outpro} call. The variables used are in the \code{provenance}
#' attribute, and \code{summary()} prints them.
#'
#' \code{outpro} takes a \code{varpro} fit or an \code{rfsrc} forest. It
#' refuses a \code{\link[varPro]{uvarpro}} fit.
#'
#' @section What you use this for:
#' This is screening for cases unlike the training data. Use it to check
#' whether a new cohort sits inside the data a forest was trained on, or to
#' list the cases whose predictions deserve a second look. The score is not a
#' probability, and it is not a prediction of the outcome: a case at the 99th
#' percentile is unusual, not "99% likely" to be anything.
#'
#' For scores that do not involve an outcome at all, see
#' \code{\link{gg_isopro}}.
#'
#' @section Matching the reference to the scores:
#' The percentile means something only when the scores and the reference were
#' computed the same way, so make both calls from the same fit with the same
#' \code{reduce}, \code{cutoff}, \code{neighbor} and \code{distancef}.
#' \code{gg_outpro()} compares the variables, weights, training means and
#' standard deviations, neighbor count and distance method, and stops when
#' they differ. For the forest-based distances (every \code{distancef} but the
#' default \code{"knn"}) there are differences it cannot see:
#' \code{max.tree}, \code{max.rules.tree}, and a different forest with the
#' same variables and weights. With \code{distancef = "kernel"} the scale is
#' estimated separately in each call, so distances from two calls are not
#' strictly comparable.
#'
#' The same settings are not always enough. With \code{reduce = TRUE}, varPro
#' recomputes the variable weights in each call, from a random sample of at
#' most 150 trees and at most 150 rules per tree (the defaults of the
#' \code{varpro} fit). With more trees than that, or larger trees, two calls
#' get different weights, and sometimes different variables, and
#' \code{gg_outpro()} stops.
#' Call \code{set.seed()} with the same value right before \code{outpro} and
#' again right before \code{outpro.null}, as in the example. Raising
#' \code{max.tree} in those two calls does not help: it is not used for the
#' weights.
#'
#' Training cases scored against their own reference have evenly spread
#' percentiles by construction. For those, look at \code{distance}.
#'
#' @param object The list returned by \code{\link[varPro]{outpro}}.
#'   \code{gg_outpro()} reads the scores in it and computes no distances
#'   itself; to score new cases, pass \code{newdata} to \code{outpro}.
#' @param ... Currently unused. Present before \code{null} so that
#'   \code{null} is only matched by name.
#' @param null Optional. The list returned by
#'   \code{\link[varPro]{outpro.null}} from the same fit and settings.
#'
#' @return A \code{data.frame} of class \code{c("gg_outpro", "data.frame")},
#'   one row per scored case, in the order they were scored. Columns:
#'   \describe{
#'     \item{obs}{Integer; case index \code{1..n}.}
#'     \item{distance}{Numeric; distance from the training data. Higher means
#'       less like the training data.}
#'     \item{percentile}{Numeric in \code{[0, 1]}; the share of reference
#'       distances no larger than this one. \code{NA} when \code{null} is not
#'       given.}
#'   }
#'   A \code{provenance} attribute records \code{source}
#'   (\code{"varPro::outpro"}), the number of cases \code{n},
#'   \code{prediction} (\code{TRUE} when \code{newdata} was scored), the
#'   \code{distancef} method, the selected \code{variables}, whether a
#'   reference was given (\code{has_null}) and its size (\code{n_null},
#'   \code{NA} without one).
#'
#' @references
#' Ishwaran H, Kogalur U (2026). \emph{varPro: Model-Independent Variable
#' Selection via the Rule-Based Variable Priority}. R package.
#' \url{https://CRAN.R-project.org/package=varPro}
#'
#' @seealso \code{\link{plot.gg_outpro}}, \code{\link{gg_isopro}},
#'   \code{\link[varPro]{outpro}}
#'
#' @examplesIf interactive() || identical(Sys.getenv("IN_PKGDOWN"), "true")
#' set.seed(42)
#' train <- mtcars[1:24, ]
#' test  <- mtcars[25:32, ]
#' vp <- varPro::varpro(mpg ~ ., data = train, ntree = 50)
#'
#' # Score the held-out cars, with the training cars as the reference.
#' # The same seed before each call gives both the same variable weights.
#' set.seed(1)
#' op <- varPro::outpro(vp, newdata = test)
#' set.seed(1)
#' ref <- varPro::outpro.null(vp)
#' gg <- gg_outpro(op, null = ref)
#' gg
#' summary(gg)
#' plot(gg, threshold = 0.95)
#'
#' @export
gg_outpro <- function(object, ..., null = NULL) {
  UseMethod("gg_outpro", object)
}

#' @export
gg_outpro.default <- function(object, ..., null = NULL) {
  stop("gg_outpro: expected the list returned by varPro::outpro(); ",
       "got an object of class ", paste(class(object), collapse = "/"), ".",
       call. = FALSE)
}

#' @export
gg_outpro.list <- function(object, ..., null = NULL) {
  .check_outpro(object, null)

  distance <- as.numeric(object$distance)
  n        <- length(distance)
  has_null <- !is.null(null)

  gg_dta <- data.frame(
    obs        = seq_len(n),
    distance   = distance,
    percentile = if (has_null) as.numeric(null$cdf(distance)) else rep(NA_real_, n)
  )
  class(gg_dta) <- c("gg_outpro", class(gg_dta))
  attr(gg_dta, "provenance") <- list(
    source     = "varPro::outpro",
    n          = n,
    prediction = isTRUE(object$oob.bits == 1),
    distancef  = object$distance.args$distancef,
    variables  = object$selected.variables,
    has_null   = has_null,
    n_null     = if (has_null) length(null$distance) else NA_integer_
  )
  invisible(gg_dta)
}

# The one place the unclassed outpro() / outpro.null() lists are vetted.
.check_outpro <- function(object, null = NULL) {
  is_scored <- function(x) {
    is.list(x) && is.numeric(x$distance) &&
      is.character(x$selected.variables) && is.list(x$distance.args)
  }
  if (!is_scored(object)) {
    stop("gg_outpro: expected the list returned by varPro::outpro(), with ",
         "`distance`, `selected.variables` and `distance.args`.",
         call. = FALSE)
  }
  if (is.null(null)) {
    return(invisible(NULL))
  }
  if (!is_scored(null) || !is.function(null$cdf)) {
    stop("gg_outpro: `null` must be the list returned by ",
         "varPro::outpro.null(), with a `cdf` function.", call. = FALSE)
  }

  settings <- function(x) {
    list(
      variables        = x$selected.variables,
      weights          = x$distance.args$weights.used,
      "training means" = x$means,
      "training sds"   = x$sds,
      neighbor         = x$neighbor,
      distancef        = x$distance.args$distancef
    )
  }
  same <- mapply(function(a, b) isTRUE(all.equal(a, b)),
                 settings(object), settings(null))
  if (!all(same)) {
    reseed <- if (!all(same[c("variables", "weights")])) {
      paste0(" varPro computes the weights from a random sample of trees and ",
             "rules, so also call set.seed() with the same value right before ",
             "each call.")
    }
    stop("gg_outpro: `null` was not computed the same way as `object`; they ",
         "differ in ", paste(names(same)[!same], collapse = ", "), ". Call ",
         "varPro::outpro() and varPro::outpro.null() on the same fit with ",
         "the same settings.", reseed, call. = FALSE)
  }
  invisible(NULL)
}
