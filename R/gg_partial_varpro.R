##=============================================================================
#' Partial dependence data from a varPro model
#'
#' \code{varPro::partialpro} returns one list, with continuous and
#' categorical predictors mixed together. This function splits that list into
#' two tidy data frames, one for each kind, and resolves the y-axis label the
#' plot method will use.
#'
#' @section What partialpro is doing:
#' A partial dependence curve answers the question, "if I hold a single
#' variable at a grid of values and average out everything else, how does
#' the model's prediction move?" That is the same question \code{rfsrc}
#' partial dependence answers. What \code{varPro::partialpro} adds is two
#' wrinkles that are worth understanding before you read the curves.
#'
#' First, \code{partialpro} filters the partial grid through an isolation
#' forest (Unlimited Virtual Twins, or UVT) so that unlikely combinations
#' of the focal variable with the rest of the data are downweighted. The
#' \code{rfsrc} version, by contrast, averages over the full marginal grid
#' regardless of plausibility. So when a covariate is highly correlated
#' with others, the two methods can disagree, and \code{partialpro}'s
#' curve is the one restricted to the data manifold.
#'
#' That isolation forest is worth one note. \code{partialpro} grows it with
#' \code{varPro::isopro}, whose \code{method} defaults to \code{"unsupv"},
#' a forest with no outcome. \code{randomForestSRC} then passes a zero-length
#' \code{yvar.wt} into its native code and decrements that pointer
#' (\code{entry.c:184}), which is undefined behaviour and is reported by
#' UBSAN builds. It is benign in practice (the pointer is formed but never
#' dereferenced), and it is an upstream issue rather than one this package
#' can fix (\code{ggRandomForests} is pure R); it is tracked as
#' \code{kogalur/randomForestSRC} issue #477. Passing \code{method = "rnd"}
#' through to \code{partialpro} avoids the unsupervised grow entirely, which
#' is what this package's own tests and examples do.
#'
#' Second, \code{partialpro} fits a local polynomial model to the
#' predicted values rather than just plotting their mean. That gives
#' three parallel curves per variable, stored as \code{yhat.par},
#' \code{yhat.nonpar}, and \code{yhat.causal}, which the plot method
#' overlays so you can see whether a smooth parametric story and the
#' raw forest predictions are telling you the same thing.
#'
#' Interpretation of the y-axis depends on the outcome (per
#' \code{varPro::partialpro}): response scale for regression, log-odds of
#' the target class for classification, and either ensemble mortality
#' (default) or RMST (if the original \code{varpro} call set
#' \code{rmst}) for survival.
#'
#' @section What's in the output:
#' We split \code{partialpro}'s mixed list into two tidy data frames so
#' the plot method does not have to. A variable with more than
#' \code{cat_limit} distinct grid points goes into \code{$continuous},
#' one row per grid point with the column means of \code{yhat.par},
#' \code{yhat.nonpar}, and \code{yhat.causal} stored as
#' \code{parametric}, \code{nonparametric}, and \code{causal}. A
#' variable at or below \code{cat_limit} goes into \code{$categorical},
#' one row per observation per category level, carrying the same three
#' columns unaveraged so the plot method can draw boxplots. Path C
#' (\code{scale = "chf"}) takes a different route: we hand the
#' underlying \code{rfsrc} forest to \code{gg_partial_rfsrc} so you get a
#' cumulative-hazard curve on the usual rfsrc scale instead. That route
#' takes \code{gg_partial_rfsrc}'s defaults: the grid of each continuous
#' predictor spans its 5th to 95th percentile (\code{trim = 0.05}), and the
#' plot draws a rug of the training values within each curve's range.
#' \code{scale = "surv"} stays on the \code{partialpro} path, through an
#' \eqn{S(\tau)} learner (see \strong{Details}).
#'
#' @section What you use this for:
#' \itemize{
#'   \item read the marginal shape of a relationship the varpro model
#'     found important: monotone, threshold, U-shape, flat;
#'   \item compare the three partialpro estimators on the same variable
#'     and flag the ones where parametric and nonparametric disagree,
#'     those are the candidates for closer inspection;
#'   \item report a survival partial dependence on the probability or
#'     cumulative-hazard scale (\code{scale = "surv"} or \code{"chf"})
#'     rather than the unbounded mortality scale.
#' }
#' A varpro partial dependence curve is a description of the model, not
#' a causal effect. The \code{causal} column is varpro's local
#' estimator, not a structural causal claim about the data-generating
#' process.
#'
#' @section Factors, bands and small data:
#' varPro one-hot encodes a factor, so a factor \code{stage} becomes the
#' terms \code{stage1}, \code{stage2}, ..., and \code{partialpro()} looks
#' terms up by those names (pass \code{xvar.names = "stage4"}, not
#' \code{"stage"}). Each level is partialled on its own, every case set to 0
#' and to 1 on that level. \code{partialpro()} leaves the factor's other level
#' columns as they were, so for a factor with three or more levels some of
#' those cases hold two levels at once; this is upstream behaviour in
#' \code{varPro::partialpro()}. Two-level factors, stored as a single 0/1
#' column, are not affected. To check a multi-level factor, use
#' \code{\link{gg_partial_rfsrc}}, which sets the factor itself to each level.
#'
#' The spread across cases is not a confidence interval. It shows how much
#' cases differ under one fitted forest; varPro's is narrower still because
#' \code{partialpro()} gives every case the cohort-mean intercept. To see
#' how uncertain the curve is, refit on subsamples. The
#' \href{https://ehrlinger.github.io/ggRandomForests/articles/varpro-small-data.html}{varPro on small or sparse
#' data} article shows both.
#'
#' @param part_dta Partial plot data from \code{varPro::partialpro}.  Each
#'   element must contain \code{xvirtual}, \code{xorg}, \code{yhat.par},
#'   \code{yhat.nonpar}, and \code{yhat.causal}.  Supply at least one of
#'   \code{part_dta} or \code{object}.
#' @param object A fitted \code{varpro} object, the forest the partial data
#'   came from.  When supplied it provides the provenance metadata, and when
#'   \code{part_dta} is \code{NULL} it is passed to
#'   \code{varPro::partialpro(object)} for you.  Required when
#'   \code{scale \%in\% c("surv","chf")}.
#' @param scale Character; the y-axis scale.  One of \code{"auto"} (default),
#'   the classification scales \code{"prob"} / \code{"prob_typical"} /
#'   \code{"odds"} / \code{"logodds"},
#'   or the survival scales \code{"rmst"} / \code{"surv"} / \code{"mortality"} /
#'   \code{"chf"}.  With \code{"auto"}: classification fits resolve to
#'   \code{"prob"} (probability of the target class) and survival fits to
#'   \code{"surv"} (survival probability at a default horizon \eqn{\tau}); see
#'   \strong{Details}.
#' @param time Numeric; the evaluation time point.  Required when
#'   \code{scale = "rmst"} (the RMST horizon \eqn{\tau}), where it now
#'   \emph{drives} the partial computation through an RMST(\eqn{\tau})
#'   learner (see \strong{Details}), not just the axis label.  Optional when
#'   \code{scale = "surv"}: it is the horizon \eqn{\tau} of the
#'   \eqn{S(\tau)} learner, read at the nearest value in
#'   \code{object\$rf\$time.interest}; if \code{NULL}, \eqn{\tau} defaults
#'   to the median follow-up time, with a message.  Optional when
#'   \code{scale = "chf"}: if supplied it is snapped to the nearest value in
#'   \code{object\$rf\$time.interest} and used for both computation and
#'   axis labeling; if \code{NULL}, three quartile time points from
#'   \code{time.interest} are used (see \code{\link{gg_partial_rfsrc}}).
#' @param nvars Integer; how many variables to keep, selected as the top
#'   \code{nvars} \strong{by varPro importance} when \code{object} is
#'   supplied (falling back to the incoming \code{part_dta} list order
#'   otherwise).  Defaults to every variable in \code{part_dta}.  See
#'   \strong{Details}.
#' @param cat_limit Integer; a variable with
#'   \code{length(xvirtual) <= cat_limit} is treated as categorical.
#'   Default \code{10}.
#' @param model Character; a label tacked onto every row, handy when you are
#'   combining results from several models in one figure.
#' @param ... Forwarded to \code{\link[varPro]{partialpro}} on the
#'   object-driven path (when \code{part_dta} is \code{NULL}).  Use this to
#'   control which variables are computed (e.g. \code{xvar.names} or
#'   \code{nvar}) or to tune the isolation-forest UVT step (\code{cut},
#'   \code{nsmp}).  Without it, \code{partialpro} falls back to
#'   \code{varPro::get.topvars(object)}, which can return few or no variables
#'   for some fits (yielding empty \code{continuous}/\code{categorical}
#'   frames).  A name you pass in \code{xvar.names} that the fit cannot reach
#'   is dropped by \code{partialpro}, so you can ask for twelve variables and
#'   get ten; \code{partialpro} warns and names the missing ones.  See
#'   \strong{Details}.  Ignored, with a warning, when \code{part_dta} is
#'   supplied.  With \code{scale = "chf"} the work goes through
#'   \code{\link{gg_partial_rfsrc}} rather than \code{partialpro}, so
#'   \code{xvar.names} is honored but the \code{partialpro}-only arguments
#'   (\code{cut}, \code{nsmp}) do not apply and are ignored with a warning.
#'
#' @details
#' **Which variables you actually get:** \code{varpro} screens twice before
#' anything reaches partial dependence.  The split-weight screen decides which
#' predictors are worth guiding the trees with, and what survives it lands in
#' \code{object$xvar.names}; \code{varPro::get.topvars} then ranks a shorter
#' list out of that.  So the design matrix, the reachable set, and the default
#' list are three different sizes; a fit on 45 predictors might carry 26 in
#' \code{object$xvar.names} and 15 in \code{get.topvars}.  \code{partialpro}
#' can only reach the middle one.  How much gets screened off depends on the
#' data and the fit, so check rather than assume: \code{length(object$xvar.names)}
#' against \code{ncol(object$x)} tells you where you stand.
#'
#' This bites when you bring a variable list in from somewhere else, say the
#' top names off an \code{rfsrc} VIMP ranking.  \code{partialpro} intersects
#' your \code{xvar.names} with what it can reach and keeps the overlap, so a
#' request for twelve variables can come back with ten.  It is the
#' intermittent kind of trap: a top-10 list may come back whole while a top-12
#' list loses two.  \code{partialpro} warns and names what it dropped, but only
#' after the isolation-forest work is done.  A quick
#' \code{setdiff(my_names, object$xvar.names)} answers the same question
#' before you spend the computation.
#'
#' For a complete view, fit with both screens off:
#' \code{varPro::varpro(..., sparse = FALSE, split.weight = FALSE)}.
#' \code{split.weight = FALSE} is the one that lifts the ceiling. It puts
#' every predictor in \code{object$xvar.names}, so partial dependence can reach
#' them all, and it leaves a strong variable's curve where it was.
#' \code{sparse = FALSE} does the smaller thing, deepening
#' \code{varPro::get.topvars} so the reported ranking shows its tail rather than
#' the screened top.  Both are \pkg{varPro}'s own arguments, and its defaults
#' (both \code{TRUE}) go the other way, toward the screened set; keep the
#' defaults when that sparser set is what you want.  \code{nvar} is not the
#' knob here; it only caps how much gets reported.
#'
#' **Which rows you actually get:** \pkg{varPro} has no imputation.  Every
#' entry point opens by growing a one-node stump through
#' \code{randomForestSRC::rfsrc} to settle the family and hand back cleaned
#' data, and that call takes \code{rfsrc}'s default \code{na.action =
#' "na.omit"}.  Any case with a missing value, in a predictor or in the
#' outcome, is deleted before the fit.  What you are told about it depends on
#' the \pkg{varPro} version.  Before 3.2.2 the deletion is silent: no warning,
#' no message, and \code{na.action = "na.impute"} passed to
#' \code{varPro::varpro} lands in \code{...}, never reaches the stump, and is
#' discarded without remark.  From 3.2.2, \code{varpro} warns with the input,
#' omitted and retained counts, records them in
#' \code{object$model.info$observations}, and stops with an error on
#' \code{na.action} (or any other argument it does not recognise) instead of
#' ignoring it.  The rows are deleted either way; 3.2.2 makes the deletion
#' visible.
#'
#' The loss compounds across predictors rather than adding up.  At 5% missing
#' per column, independently, retention is \eqn{0.95^p}: 60% of rows at 10
#' predictors, 36% at 20, 8% at 50.  On a wide clinical frame a little
#' missingness everywhere can delete most of the cohort.  Before 3.2.2 nothing
#' in the fit records it: \code{object$rf$n} is the count \emph{after}
#' deletion and no original is kept, so neither you nor this package can
#' recover the number from the object.  On any version, check before you fit:
#' \code{nrow(dta)} against \code{sum(complete.cases(dta))}.
#'
#' **Imputing first, without inventing outcomes:** \code{varPro::roughfix}
#' does mean and modal fill, \code{randomForestSRC::impute} does the
#' forest-based job, and varPro's own help pages use the latter.  Both fill
#' \strong{every} column they are handed, the outcome included, so where the
#' outcome is itself missing they manufacture it, and the release rules are
#' then fit partly to invented responses.  Put the observed outcome back and
#' drop the cases that never had one:
#'
#' \preformatted{
#' imp   <- randomForestSRC::impute(y ~ ., data = dta)
#' imp$y <- dta$y                    # restore the observed outcome
#' imp   <- imp[!is.na(imp$y), ]     # drop cases with no real outcome
#' }
#'
#' That is von Hippel's impute-then-delete: keep the outcome in the imputation
#' model, since leaving it out attenuates the associations varPro is looking
#' for, then discard the cases whose outcome was imputed, which carry no
#' information about the response.  Only the deletion step depends on having
#' missing outcomes; the imputation matters whenever a \emph{predictor} is
#' missing.  Two cautions.  Imputing with the outcome stamps its signal into
#' the filled predictor cells, which is right for a single fit but crosses
#' fold boundaries in \code{varPro::cv.varpro}; impute inside the folds if
#' the selection error has to mean anything.  And a completed frame is one
#' dataset, not many, so the curves here carry no uncertainty from the
#' imputation; read them as conditional on it.
#'
#' **\code{nvars} selects by importance, not by list position:** when
#' \code{object} is supplied, the variables in \code{part_dta} are first
#' reordered by their rank in \code{varPro::get.topvars(object)}, and
#' \code{nvars} then keeps the top \code{nvars} of \emph{that} ordering,
#' not the first \code{nvars} elements as they arrived.
#' \code{get.topvars()} typically ranks far fewer variables than
#' \code{part_dta} contains; any variable it does not rank keeps its
#' incoming order and is appended after the ranked block, so nothing is
#' ever dropped from consideration, only reordered.  The returned
#' \code{continuous$name} / \code{categorical$name} column is a
#' \code{factor} whose levels follow this same importance order (raw list
#' order when no \code{object} was supplied), so facet panels and legend
#' entries sort by importance rather than alphabetically.
#'
#' **Scale detection:** with \code{scale = "auto"} and an \code{object} in
#' hand, the scale resolves to \code{"surv"} for a survival forest,
#' \code{"prob"} for a classification forest and \code{"generic"} for a
#' regression forest.  We do not
#' read an RMST horizon \eqn{\tau} off the \code{varpro} object.  Before
#' \pkg{varPro} 3.2.2 there is none to read; from 3.2.2 one is recorded only
#' when \code{varpro} itself was fit with an \code{rmst} horizon.  So RMST
#' output requires you to pass \code{scale = "rmst", time = tau} explicitly.
#'
#' **RMST partial dependence (scale = "rmst"):** \code{varPro::partialpro}
#' has no time argument, so its default survival learner returns ensemble
#' mortality at every horizon.  Before \pkg{varPro} 3.2.2 a horizon passed
#' through \code{...} is silently dropped, and multi-horizon plots built that
#' way differ only by Monte-Carlo noise, not by \eqn{\tau}; from 3.2.2
#' \code{partialpro} stops with an error instead.  To get a genuine RMST(\eqn{\tau})
#' curve, \code{scale = "rmst"} supplies \code{partialpro} a \code{learner}
#' that returns \eqn{\mathrm{RMST}(\tau)=\int_0^\tau S(t)\,dt} from the
#' survival forest, so the curve actually depends on \eqn{\tau}.  This path
#' \strong{recomputes} from \code{object}, so it needs \code{object} (a
#' survival fit) with \code{part_dta = NULL}; a precomputed \code{part_dta}
#' can only be relabeled, and \code{gg_partial_varpro} warns when you try.
#' A \eqn{\tau} beyond the model's largest event time is truncated there
#' (with a warning), since \eqn{S(t)} cannot be extrapolated.
#'
#' **Classification scale (scale = "prob"/"odds"/"logodds"):**
#' \code{varPro::partialpro} returns classification effects as \emph{log-odds}
#' of the target class.  \code{scale = "prob"} (the classification default)
#' back-transforms to probability \eqn{P(Y = \mathrm{target})}, \code{"odds"} to
#' the odds, and \code{"logodds"} keeps the raw scale.  The back-transform is
#' applied per observation \emph{before} averaging, so the curve is the mean
#' predicted probability, not the probability of the mean log-odds.
#'
#' **Restoring each subject's level (scale = "prob"):** \code{partialpro} fits
#' each subject's curve separately but returns every row at the cohort-mean
#' intercept, keeping only the subject's own slope. On the log-odds scale that
#' sets every subject to the average log-odds, and averaging per-subject
#' probabilities then no longer gives the expected proportion. So for
#' \code{"prob"}, \code{gg_partial_varpro} shifts each subject's curve to pass
#' through that subject's own out-of-bag log-odds at its observed value of the
#' variable, and then back-transforms and averages. The shape
#' \code{partialpro} fitted is unchanged. This needs \code{object}, the
#' classification fit, and is recorded as \code{anchored} in the provenance.
#' Without \code{object}, or when \code{...} passes \code{partialpro} a custom
#' \code{learner} or \code{newdata}, the curve is left as \code{partialpro}
#' returned it (with a warning when \code{object} is missing). A precomputed
#' \code{part_dta} is anchored whenever \code{object} is supplied, which
#' assumes it came from \code{partialpro(object)} with its default learner; a
#' \code{part_dta} built with your own learner should be passed with
#' \code{scale = "logodds"} instead. A subject that was never out of bag takes
#' its in-bag prediction as its anchor. Binary variables
#' are never shifted, because \code{partialpro} already returns per-subject
#' levels for them.  The
#' \code{causal} contrast is shown only on \code{"logodds"} (see
#' \code{\link{plot.gg_partial_varpro}}).
#'
#' **Two probability scales, and why they disagree (scale = "prob" vs
#' "prob_typical"):** \code{partialpro} returns a matrix of per-subject
#' log-odds, one row per observation and one column per grid point. Collapsing
#' it to a curve takes an average and a back-transform, and the \emph{order}
#' of those two steps is a modelling choice, not a detail:
#'
#' \deqn{\mathrm{prob}(x) = \frac{1}{n}\sum_i \mathrm{logit}^{-1}(z_i(x))
#'   \qquad
#'   \mathrm{prob\_typical}(x) = \mathrm{logit}^{-1}\!\left(
#'   \frac{1}{n}\sum_i z_i(x)\right)}
#'
#' \code{"prob"} (the classification default) transforms per observation and
#' then averages, so the curve is the \strong{mean predicted probability},
#' the expected proportion of this cohort, and the standard partial dependence
#' quantity on a probability scale. \code{"prob_typical"} averages on the
#' log-odds scale and then transforms once, giving the probability for a
#' \strong{subject sitting at the mean log-odds}.
#'
#' These are different estimands and they do not agree.
#' \eqn{\mathrm{logit}^{-1}} is concave above zero and convex below it, so by
#' Jensen's inequality \code{"prob"} is pulled toward \eqn{0.5} relative to
#' \code{"prob_typical"}, at both ends of the curve. The gap widens with the
#' spread of per-subject log-odds, and on a heterogeneous cohort it is not
#' small. In a simulation where a second variable spreads the subjects'
#' log-odds to an SD near 4, one point reads \eqn{0.13} under
#' \code{"prob_typical"} and \eqn{0.35} under \code{"prob"}, against a true
#' partial dependence of \eqn{0.38}. Before the level restoration described
#' above, \code{"prob"} read \eqn{0.14} there: with every subject at the mean
#' log-odds, the two scales nearly coincide. \code{"prob_typical"} uses
#' \code{partialpro}'s values as returned.
#'
#' Which to report is a question about the claim, not about the code. If the
#' sentence is "what fraction of these patients would wean", that is
#' \code{"prob"}. If it is "what would we predict for a typical patient", that
#' is \code{"prob_typical"}, while remembering that the mean-log-odds
#' subject need not resemble anyone in the data. A figure captioned as a
#' percentage of patients wants \code{"prob"}.
#'
#' The distinction applies only to the \code{continuous} frame. The
#' \code{categorical} frame keeps its values unaveraged so the plot method can
#' draw boxplots, so there is no averaging order to choose and the two scales
#' return the same numbers there.
#'
#' **Survival probability (scale = "surv"):** \code{scale = "surv"} (the
#' survival default) computes \eqn{S(\tau \mid x)} through \code{partialpro}
#' (the same UVT engine as mortality and RMST), bounded in \eqn{[0, 1]}.
#' \code{partialpro} smooths each case's \eqn{S(\tau)} with an unbounded
#' polynomial, so where survival is near 1 the averaged curve can run slightly
#' past it; the curve is clamped to \eqn{[0, 1]} after averaging, and the
#' categorical frame per value.  The curve is still the average of the smoothed
#' per-case \eqn{S(\tau)}, with only impossible values changed.  When
#' \code{time} is not supplied, \eqn{\tau} defaults to the \strong{median
#' follow-up time} of the fit, a data-driven horizon that is always in the
#' model's own time units, so it cannot be mis-specified the way a hand-typed
#' \eqn{\tau} can.  The resolved \eqn{\tau} is reported in a message and the
#' axis label; pass \code{time = tau} to choose another.  \code{scale =
#' "mortality"} keeps the unbounded ensemble-mortality score as an explicit
#' opt-in.
#'
#' **Ensemble mortality (scale = "mortality"):** here the y-axis is
#' \emph{ensemble mortality}, the expected number of events a subject would
#' see if they were exposed to the study-average cumulative hazard.  It is
#' the same quantity as the \code{rfsrc} \code{predicted} value for survival
#' forests (Ishwaran, Kogalur, Blackstone & Lauer, 2008
#' <doi:10.1214/08-AOAS169>).  This is an \strong{unbounded relative-risk
#' score}, \emph{not} a survival probability and not \eqn{1 - S(t)}; don't
#' read it as one.  For a bounded, time-anchored survival summary, use
#' \code{scale = "rmst", time = tau} (restricted mean survival time, in the
#' time units of the outcome) or \code{scale = "surv"} / \code{"chf"}.
#'
#' @return A named list of class \code{"gg_partial_varpro"} with elements:
#' \describe{
#'   \item{continuous}{data.frame with columns \code{variable},
#'     \code{parametric}, \code{nonparametric}, \code{causal}, \code{name}
#'     (and optionally \code{model}).}
#'   \item{categorical}{data.frame with the same columns, one row per
#'     observation per category level.}
#' }
#' A \code{"provenance"} attribute carries \code{source}, \code{family},
#' \code{ntree}, \code{n}, \code{scale}, \code{rmst_tau},
#' \code{xvar.names}, and \code{path}.
#'
#' @references
#' von Hippel PT (2007).
#' Regression with missing Ys: An improved strategy for analyzing multiply
#' imputed data. \emph{Sociological Methodology}, \bold{37}(1), 83--117.
#' \doi{10.1111/j.1467-9531.2007.00180.x}.
#'
#' Ishwaran H, Kogalur UB, Blackstone EH, Lauer MS (2008).
#' Random survival forests. \emph{The Annals of Applied Statistics},
#' \bold{2}(3), 841--860. \doi{10.1214/08-AOAS169}.
#'
#' Ishwaran H, Blackstone EH (2025).
#' Harnessing the power of virtual (digital) twins: Graphical causal tools for
#' understanding patient and hospital differences.
#' \emph{Computational and Structural Biotechnology Journal}, \bold{28}, 312.
#'
#' @seealso \code{\link{plot.gg_partial_varpro}},
#'   \code{\link{gg_varpro}}, \code{\link{gg_vimp}},
#'   \code{\link{gg_partialpro}} (deprecated),
#'   \code{\link{gg_partial_rfsrc}}, \code{\link{varpro_feature_names}}
#'
#' @examples
#' set.seed(42)
#' n_obs <- 30; n_pts <- 15
#' mock_data <- list(
#'   age = list(
#'     xvirtual    = seq(30, 80, length.out = n_pts),
#'     xorg        = sample(seq(30, 80, by = 5), n_obs, replace = TRUE),
#'     yhat.par    = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
#'     yhat.nonpar = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
#'     yhat.causal = matrix(rnorm(n_obs * n_pts), nrow = n_obs)
#'   ),
#'   sex = list(
#'     xvirtual    = c(0, 1),
#'     xorg        = sample(c(0, 1), n_obs, replace = TRUE),
#'     yhat.par    = matrix(rnorm(n_obs * 2), nrow = n_obs),
#'     yhat.nonpar = matrix(rnorm(n_obs * 2), nrow = n_obs),
#'     yhat.causal = matrix(rnorm(n_obs * 2), nrow = n_obs)
#'   )
#' )
#' ## The two probability scales differ by the ORDER of averaging and
#' ## back-transform, and disagree whenever subjects are heterogeneous.
#' ## Mock data has no fit, so "prob" cannot restore subject levels and warns.
#' pa <- suppressWarnings(gg_partial_varpro(mock_data, scale = "prob"))
#' pt <- gg_partial_varpro(mock_data, scale = "prob_typical")
#' head(data.frame(prob = pa$continuous$parametric,
#'                 prob_typical = pt$continuous$parametric))
#'
#' result <- gg_partial_varpro(mock_data, scale = "logodds")
#' head(result$continuous)
#' head(result$categorical)
#'
#' \donttest{
#' ## The object-driven path: hand gg_partial_varpro() the varpro fit and let
#' ## it call partialpro() for you.  This is where the reachability ceiling
#' ## shows up (see Details).
#' set.seed(42)
#' vp <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 50)
#'
#' ## Three different sizes.  partialpro() can only reach the second.
#' ncol(vp$x)                    # predictors in the data
#' length(vp$xvar.names)         # what the fit reaches
#' length(varPro::get.topvars(vp))   # the default when xvar.names is absent
#'
#' ## Say these came from an rfsrc VIMP ranking.  Check what the fit cannot
#' ## reach before you spend the computation -- this is the habit worth having.
#' wanted <- c("wt", "hp", "qsec", "vs")
#' setdiff(wanted, vp$xvar.names)
#'
#' ## Ask anyway and partialpro() warns, naming what it dropped.
#' ## (method = "rnd" is passed through to partialpro(); see the note on
#' ## isolation-forest method in Details.)
#' pd <- gg_partial_varpro(object = vp, xvar.names = wanted,
#'                         method = "rnd")
#'
#' ## Refitting without the split-weight screen reaches every predictor.
#' vp_all <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 50,
#'                          split.weight = FALSE)
#' length(vp_all$xvar.names)
#' setdiff(wanted, vp_all$xvar.names)   # empty; nothing to drop
#' }
#'
#' @importFrom varPro partialpro
#' @export
gg_partial_varpro <- function(part_dta  = NULL,
                               object    = NULL,
                               scale     = c("auto", "prob", "prob_typical",
                                             "odds", "logodds",
                                             "rmst", "surv", "mortality", "chf"),
                               time      = NULL,
                               nvars     = NULL,
                               cat_limit = 10,
                               model     = NULL,
                               ...) {
  scale <- match.arg(scale)

  ## ---- Input validation --------------------------------------------------
  .validate_varpro_inputs(part_dta, object, scale, time)
  if (!is.null(part_dta) && ...length() > 0L) {
    warning("gg_partial_varpro: arguments in '...' are ignored because ",
            "'part_dta' is supplied (nothing is recomputed).", call. = FALSE)
  }

  ## Resolve 'auto' to a concrete scale once; all routing, conversion, labels
  ## and provenance below use the resolved value. (Validation above used the
  ## raw scale, which must still distinguish 'auto'.)
  scale <- .resolve_varpro_scale(
    scale, if (!is.null(object)) object$family else NA_character_)

  ## ---- C-path: route CHF through gg_partial_rfsrc ------------------------
  ## (surv now uses the partialpro S(t) learner on path A, below.)
  ## 'xvar.names' is honored here as it is on path A; the rest of '...' is
  ## partialpro's own vocabulary and means nothing to gg_partial_rfsrc(), which
  ## has no '...' to absorb it.
  if (!is.null(object) && scale == "chf") {
    ## Capture dots once. [["..."]] rather than $: `$` partial-matches on a
    ## list, so a dots argument merely starting with "xvar.names" would be
    ## taken as the variable request.
    dots <- list(...)
    .warn_varpro_cpath_dots(dots)
    return(.gg_partial_varpro_cpath(object, scale, time, model,
                                    xvar.names = dots[["xvar.names"]]))
  }

  ## ---- Survival default horizon: surv/rmst fill tau from the data --------
  time <- .resolve_default_tau(part_dta, object, scale, time)

  ## ---- RMST guardrails (A-path) ------------------------------------------
  .warn_varpro_rmst(part_dta, object, scale, time)

  ## ---- A-path: partialpro-based partial dependence -----------------------
  ## scale = "rmst" drives the partialpro computation with an RMST(tau)
  ## learner so the curve genuinely depends on tau, rather than relabeling
  ## the default ensemble-mortality curve.  This requires recomputing from
  ## 'object'; a precomputed 'part_dta' can only be relabeled (warned above).
  ## '...' (e.g. xvar.names, nvar, cut) is forwarded to partialpro() so the
  ## object-driven path can select/limit variables the same way an explicit
  ## partialpro() call would -- otherwise it falls back to get.topvars(object).
  ## 'value_scale' differs from the reported 'scale' only for surv recomputed
  ## here: those values are S(tau) from our learner and get clamped to [0, 1].
  value_scale <- scale
  ## '...' reaches partialpro() only when part_dta is computed here; otherwise
  ## it is warned as ignored above and must not change the result.
  pp_dots <- if (is.null(part_dta)) names(list(...)) else character(0)
  if (is.null(part_dta)) {
    if (scale == "surv") value_scale <- "surv_learner"
    learner <- switch(scale,
      rmst = .rmst_learner(object, time),
      surv = .surv_learner(object, time),
      NULL)
    part_dta <- if (is.null(learner)) {
      varPro::partialpro(object, ...)
    } else {
      varPro::partialpro(object, learner = learner, ...)
    }
  }
  ## Rank BEFORE slicing.  Slicing first would make nvars mean "the first n list
  ## elements", which is an arbitrary subset rather than the top n by importance.
  ord <- .varpro_importance_order(part_dta, object)
  if (!is.null(ord)) {
    part_dta <- part_dta[ord]
  }

  if (is.null(nvars)) {
    nvars <- length(part_dta)
  }
  nvars <- min(nvars, length(part_dta))

  prov <- .varpro_provenance(object, scale, time, path = "A",
                             target = .varpro_target(object, list(...)))

  anc <- .anchor_prob_scale(part_dta, object, scale, prov$target, pp_dots)
  part_dta      <- anc$part_dta
  prov$anchored <- anc$anchored

  dfs <- .build_varpro_dfs(part_dta, nvars, cat_limit, value_scale)
  continuous  <- dfs$continuous
  categorical <- dfs$categorical

  if (!is.null(model)) {
    continuous$model  <- model
    categorical$model <- model
  }

  result <- list(continuous = continuous, categorical = categorical)
  class(result) <- c("gg_partial_varpro", "list")
  attr(result, "provenance") <- prov
  result
}

## ---------------------------------------------------------------------------
## Internal helpers

#' @keywords internal
.validate_varpro_inputs <- function(part_dta, object, scale, time) {
  if (is.null(part_dta) && is.null(object)) {
    stop("at least one of 'part_dta' or 'object' must be supplied",
         call. = FALSE)
  }
  if (scale %in% c("surv", "chf") && is.null(object)) {
    stop("scale = '", scale, "' requires 'object' (the varpro fit)",
         call. = FALSE)
  }
  ## A supplied 'part_dta' must be named: the names ARE the variable identities.
  ## Without them the constructor cannot build a 'name' column at all, and the
  ## omission surfaces two calls later as an opaque facet_wrap() failure rather
  ## than as a complaint about the input that caused it.
  ## An EMPTY part_dta is a different case and stays legal: it has no variables
  ## to name, and downstream code already handles a zero-row result.
  if (!is.null(part_dta) && length(part_dta) > 0L) {
    nms <- names(part_dta)
    if (is.null(nms) || any(is.na(nms)) || !all(nzchar(nms))) {
      stop("'part_dta' must be a named list; its names identify the variables. ",
           "varPro::partialpro() returns one, so unnamed input usually means the ",
           "names were dropped in transit.", call. = FALSE)
    }
  }
  .validate_partial_time(time)
  if (scale %in% c("rmst", "surv"))
    .validate_surv_scale_inputs(part_dta, object, scale)
  invisible(NULL)
}

## 'time' drives RMST integration (and the surv/chf snap) as a scalar; a vector
## would silently recycle, so require a single finite numeric when supplied.
#' @keywords internal
.validate_partial_time <- function(time) {
  if (!is.null(time) &&
      (!is.numeric(time) || length(time) != 1L || !is.finite(time))) {
    stop("'time' must be a single finite numeric value (the horizon tau)",
         call. = FALSE)
  }
  invisible(NULL)
}

## Survival learner scales (rmst/surv) need a survival fit when recomputing
## from 'object'. tau is optional now (defaults to median follow-up).
#' @keywords internal
.validate_surv_scale_inputs <- function(part_dta, object, scale) {
  if (is.null(part_dta) && !is.null(object) &&
      !identical(object$family, "surv")) {
    stop("scale = '", scale, "' requires a survival varpro fit ",
         "(object$family == \"surv\")", call. = FALSE)
  }
  invisible(NULL)
}

## Surface the two horizon traps for the learner scales (rmst/surv): a
## precomputed part_dta can't be driven by tau (it carries only the scale
## label), and a tau past the model's largest event time is truncated there.
## Also flag a 'time' a scale ignores.
#' @keywords internal
.warn_varpro_rmst <- function(part_dta, object, scale, time) {
  if (scale %in% c("rmst", "surv")) {
    if (!is.null(part_dta)) {
      warning("gg_partial_varpro: scale = '", scale, "' cannot drive the ",
              "partial computation from a precomputed 'part_dta' (the values ",
              "are whatever was passed in, carrying a '", scale, "' label ",
              "only). Supply 'object' with part_dta = NULL for a genuine ",
              scale, " curve.", call. = FALSE)
    } else if (!is.null(object)) {
      ## Only tau beyond the largest event time is truncated: S(t) cannot be
      ## extrapolated past max(ti).  A small tau is fine.
      ti <- object$rf$time.interest
      if (!is.null(ti) && time > max(ti)) {
        warning(sprintf(
          paste0("gg_partial_varpro: horizon tau = %g for scale = '%s' ",
                 "exceeds the model's largest event time (%g); it is ",
                 "truncated there, since S(t) cannot be extrapolated beyond ",
                 "it."),
          time, scale, max(ti)), call. = FALSE)
      }
    }
  } else if (!is.null(time)) {
    ## 'time' only feeds rmst/surv/chf; warn when the resolved scale ignores it.
    fam      <- if (!is.null(object)) object$family else NA_character_
    resolved <- .resolve_varpro_scale(scale, fam)
    if (!resolved %in% c("rmst", "surv", "chf")) {
      warning("gg_partial_varpro: 'time' is ignored for scale = '", scale,
              "' (resolved to '", resolved, "').", call. = FALSE)
    }
  }
  invisible(NULL)
}

## RMST(tau) learner for varPro::partialpro: maps feature rows to
## RMST(tau) = integral_0^tau S(t) dt from the survival forest in object$rf.
## Called with no argument it returns OOB predictions on the training data,
## matching partialpro's default-learner contract.
#' @keywords internal
.rmst_learner <- function(object, tau) {
  rf <- object$rf
  function(newx) {
    if (missing(newx)) {
      pr   <- randomForestSRC::predict.rfsrc(rf, perf.type = "none")
      surv <- pr$survival.oob
      if (is.null(surv)) surv <- pr$survival
    } else {
      pr   <- randomForestSRC::predict.rfsrc(rf, newx, perf.type = "none")
      surv <- pr$survival
    }
    ## Integrate against THIS prediction's own time grid: predict.rfsrc may
    ## return survival on a different grid than rf$time.interest (e.g. for
    ## newdata), and a mismatch would silently misalign the integral.
    times <- pr$time.interest
    if (is.null(times)) times <- rf$time.interest
    .rmst_from_survival(surv, times, tau)
  }
}

## Restricted mean survival time from a survival matrix:
## RMST(tau) = integral_0^tau S(t) dt.  'surv' is n x J with column k =
## S(times[k]) (randomForestSRC layout); the curve is constant on each
## [times[k-1], times[k]) interval, S = 1 on [0, times[1]).  Beyond
## max(times) S cannot be extrapolated, so RMST is truncated there.
#' @keywords internal
.rmst_from_survival <- function(surv, times, tau) {
  if (is.null(dim(surv))) surv <- matrix(surv, nrow = 1L)
  n_times <- length(times)
  ## Columns of `surv` must line up 1:1 with `times`, else the integration
  ## below silently misaligns (R recycles / drops via negative indexing) and
  ## returns a wrong RMST. Fail loud instead.
  if (ncol(surv) != n_times) {
    stop(sprintf(paste0(".rmst_from_survival: survival matrix has %d column(s) ",
                        "but %d time point(s); the grids must match."),
                 ncol(surv), n_times), call. = FALSE)
  }
  t_left  <- c(0, times)                                  # length J + 1
  upper   <- pmin(t_left[-1], tau)                        # length J
  lower   <- pmin(t_left[-(n_times + 1L)], tau)           # length J
  width   <- pmax(upper - lower, 0)                       # length J
  ## Survival level on interval k is S at its left endpoint: 1, then S(t_{k-1}).
  level   <- cbind(1, surv[, -n_times, drop = FALSE])     # n x J
  as.numeric(level %*% width)
}

## Survival probability at horizon tau from a survival matrix: the S(tau)
## column, snapped to the nearest event time. `surv` is n x J with column k =
## S(times[k]) (randomForestSRC layout).
#' @keywords internal
.surv_at_tau <- function(surv, times, tau) {
  if (is.null(dim(surv))) surv <- matrix(surv, nrow = 1L)
  if (ncol(surv) != length(times)) {
    stop(sprintf(paste0(".surv_at_tau: survival matrix has %d column(s) but ",
                        "%d time point(s); the grids must match."),
                 ncol(surv), length(times)), call. = FALSE)
  }
  surv[, which.min(abs(times - tau))]
}

## S(tau) learner for varPro::partialpro: maps feature rows to S(tau | x) from
## the survival forest in object$rf. Same prediction machinery as
## .rmst_learner; pulls the S(tau) column instead of integrating.
#' @keywords internal
.surv_learner <- function(object, tau) {
  rf <- object$rf
  function(newx) {
    if (missing(newx)) {
      pr   <- randomForestSRC::predict.rfsrc(rf, perf.type = "none")
      surv <- pr$survival.oob
      if (is.null(surv)) surv <- pr$survival
    } else {
      pr   <- randomForestSRC::predict.rfsrc(rf, newx, perf.type = "none")
      surv <- pr$survival
    }
    times <- pr$time.interest
    if (is.null(times)) times <- rf$time.interest
    .surv_at_tau(surv, times, tau)
  }
}

## Fill a missing horizon for surv/rmst with the median-follow-up default --
## but only when recomputing from 'object' (part_dta = NULL). A precomputed
## part_dta is label-only, so picking/announcing a horizon there would mislead,
## and .default_surv_tau() assumes a survival rf.
#' @keywords internal
.resolve_default_tau <- function(part_dta, object, scale, time) {
  if (is.null(part_dta) && !is.null(object) &&
      scale %in% c("surv", "rmst") && is.null(time)) {
    time <- .default_surv_tau(object)
    message("gg_partial_varpro: using default horizon tau = ", signif(time, 4),
            " (median follow-up). Set 'time' to choose another.")
  }
  time
}

## Data-driven, units-safe default horizon for survival scales: the median
## observed follow-up time (the survival response's time column). Always in the
## model's own units, so it cannot mismatch them. Falls back to the median of
## the distinct event times if the raw response is not reachable.
#' @keywords internal
.default_surv_tau <- function(object) {
  rf  <- object$rf
  yv  <- rf$yvar
  tms <- NULL
  if (!is.null(yv)) {
    yv   <- as.data.frame(yv)
    tcol <- if (!is.null(rf$yvar.names)) rf$yvar.names[1] else names(yv)[1]
    tms  <- suppressWarnings(as.numeric(yv[[tcol]]))
  }
  if (is.null(tms) || !any(is.finite(tms))) tms <- rf$time.interest
  stats::median(tms, na.rm = TRUE)
}

## Classification target class label: the `target` passed through ... if any,
## else the last factor level of the response (partialpro's default target).
## NA for non-classification fits or when only part_dta is supplied.
## partialpro() fits each case's curve separately but returns every case at the
## cohort-mean intercept (yhat.par = global.mean + B %*% x^k). On the log-odds
## scale that pins every case to the mean log-odds, so "prob"'s per-case
## plogis-then-average no longer gives the expected proportion of the cohort.
## Put each case's level back: shift its curve so it passes through the case's
## own OOB log-odds at its observed x. The shape (the slopes partialpro kept) is
## untouched. Binary variables are skipped: partialpro returns per-case level
## means for them, without the swap. A case whose local fit failed comes back
## from varPro >= 3.3.1 as an all-NA row; it has no level to restore, so it
## stays NA and the column means leave it out.
#' @keywords internal
.anchor_varpro_levels <- function(part_dta, anchor) {
  for (k in seq_along(part_dta)) {
    feat <- part_dta[[k]]
    if (length(unique(feat$xorg)) == 2L || is.null(feat$case)) next
    offset <- vapply(seq_along(feat$case), function(i) {
      r <- feat$case[i]
      if (sum(is.finite(feat$yhat.par[i, ])) < 2L) return(NA_real_)
      anchor[r] - stats::approx(feat$xvirtual, feat$yhat.par[i, ], feat$xorg[r],
                                rule = 2)$y
    }, numeric(1))
    feat$yhat.par    <- feat$yhat.par    + offset
    feat$yhat.nonpar <- feat$yhat.nonpar + offset
    part_dta[[k]] <- feat
  }
  part_dta
}

## "prob" averages per-case probabilities, which needs each case's own level;
## see .anchor_varpro_levels(). The anchors are the forest's OOB predictions,
## so a caller's own learner or newdata puts the curves on a footing the
## anchors don't share, and those are left as partialpro returned them.
#' @keywords internal
.anchor_prob_scale <- function(part_dta, object, scale, target, dot_names) {
  if (scale != "prob") return(list(part_dta = part_dta, anchored = FALSE))
  if (!is.null(object$rf) && identical(object$family, "class") &&
      !any(c("learner", "newdata") %in% dot_names)) {
    return(list(part_dta = .anchor_varpro_levels(
                  part_dta, .varpro_oob_logodds(object, target)),
                anchored = TRUE))
  }
  if (is.null(object)) {
    warning("gg_partial_varpro: scale = 'prob' without 'object' cannot ",
            "restore each case's level, so the curve averages cases pinned ",
            "to the cohort-mean log-odds and is not the expected ",
            "proportion. Supply 'object' (the classification varpro fit).",
            call. = FALSE)
  }
  list(part_dta = part_dta, anchored = FALSE)
}

## Per-row OOB log-odds of the target class, clamped at 0.001 as partialpro's
## own mylogodds() is, so the anchor and the curves share a scale. A case that
## was never out of bag (common with few trees) has no OOB prediction; it takes
## its in-bag one instead, since an NA anchor would drop the case from the
## average without saying so.
#' @keywords internal
.varpro_oob_logodds <- function(object, target) {
  pr  <- randomForestSRC::predict.rfsrc(object$rf, perf.type = "none")
  pick <- function(p) {
    if (is.null(p) || is.null(dim(p))) return(p)
    ## 'target' is a class label, or an index when passed as a number.
    col <- if (target %in% colnames(p)) target else as.integer(target)
    p[, col]
  }
  p   <- pick(pr$predicted.oob)
  inb <- pick(pr$predicted)
  if (is.null(p)) p <- inb
  miss <- is.na(p)
  p[miss] <- inb[miss]
  stats::qlogis(pmin(pmax(p, 1e-3), 1 - 1e-3))
}

#' @keywords internal
.varpro_target <- function(object, dots) {
  if (is.null(object) || !identical(object$family, "class"))
    return(NA_character_)
  if (!is.null(dots$target)) return(as.character(dots$target))
  lv <- levels(object$y.org)
  if (is.null(lv)) lv <- levels(as.factor(object$y))
  if (is.null(lv)) NA_character_ else lv[length(lv)]
}

#' @keywords internal
.varpro_provenance <- function(object, scale, time, path = "A", target = NA) {
  prov_family <- if (!is.null(object)) object$family     else NA_character_
  prov_xvars  <- if (!is.null(object)) object$xvar.names else NA_character_
  prov_n      <- if (!is.null(object)) nrow(object$x)    else NA_integer_
  prov_ntree  <- if (!is.null(object)) object$max.tree   else NA_integer_
  scale_used  <- .resolve_varpro_scale(scale, prov_family)
  list(
    source     = "varPro",
    family     = prov_family,
    ntree      = prov_ntree,
    n          = prov_n,
    scale      = scale_used,
    rmst_tau   = time,
    target     = target,
    xvar.names = prov_xvars,
    path       = path
  )
}

#' @keywords internal
.build_varpro_dfs <- function(part_dta, nvars, cat_limit, scale = "generic") {
  bounded   <- .is_bounded_scale(scale)
  cont_list <- list()
  cat_list  <- list()
  .warn_empty_varpro(part_dta, nvars)
  for (feature in seq_len(nvars)) {
    feat      <- part_dta[[feature]]
    feat_name <- names(part_dta)[[feature]]
    if (length(feat$xvirtual) > cat_limit) {
      plt.df <- dplyr::bind_cols(
        variable      = feat$xvirtual,
        parametric    = .varpro_column_summary(feat$yhat.par,    scale),
        nonparametric = .varpro_column_summary(feat$yhat.nonpar, scale),
        # `causal` is a centered contrast: not shown on bounded scales
        causal        = if (bounded) NA_real_ else
          colMeans(feat$yhat.causal, na.rm = TRUE)
      )
      plt.df$name <- feat_name
      cont_list[[feature]] <- plt.df
    } else {
      cat_list[[feature]] <- .process_cat_var(feat, feat_name, scale)
    }
  }
  ## 'name' must be a factor: as a character column facet_wrap() re-sorts it
  ## alphabetically and the importance order established above is discarded.
  lvls <- unique(names(part_dta)[seq_len(nvars)])
  cont <- dplyr::bind_rows(cont_list)
  cats <- .bind_cat_list(cat_list)
  if (nrow(cont) > 0L && !is.null(lvls) && length(lvls) > 0L)
    cont$name <- factor(cont$name, levels = lvls)
  if (nrow(cats) > 0L && !is.null(lvls) && length(lvls) > 0L)
    cats$name <- factor(cats$name, levels = lvls)

  list(continuous = cont, categorical = cats)
}

## Each variable's 'variable' column carries its own level order, and may be
## an ordered or unordered factor or a plain vector; vctrs refuses to bind
## mixed factor types. Bind as character, then restore one factor whose levels
## run through each variable's levels in turn, ordered only when every
## variable's was. Each variable's rows are bound in its own level order, which
## is what the plot reads: pooled levels misorder overlapping labels (grids
## c(2, 3) and c(1, 2) pool to 2, 3, 1).
#' @keywords internal
.bind_cat_list <- function(cat_list) {
  ## cat_list is indexed by feature, so continuous variables leave NULLs
  cat_list <- Filter(Negate(is.null), cat_list)
  cat_list <- lapply(cat_list, function(x) {
    if (is.factor(x$variable)) x[order(x$variable), , drop = FALSE] else x
  })
  cat_lvls <- unique(unlist(lapply(cat_list, function(x) {
    if (is.factor(x$variable)) levels(x$variable) else
      unique(as.character(x$variable))
  })))
  cat_ordered <- length(cat_list) > 0L &&
    all(vapply(cat_list, function(x) is.ordered(x$variable), logical(1L)))
  cat_list <- lapply(cat_list, function(x) {
    x$variable <- as.character(x$variable)
    x
  })
  cats <- dplyr::bind_rows(cat_list)
  if (nrow(cats) > 0L)
    cats$variable <- factor(cats$variable, levels = cat_lvls,
                            ordered = cat_ordered)
  cats
}

## varPro >= 3.3.1 marks failed fits NA rather than returning a flat curve; a
## variable with none left would otherwise plot as a silent empty panel.
#' @keywords internal
.warn_empty_varpro <- function(part_dta, nvars) {
  shown <- part_dta[seq_len(nvars)]
  empty <- vapply(shown, function(feat) {
    !any(is.finite(feat$yhat.par)) && !any(is.finite(feat$yhat.nonpar))
  }, logical(1))
  if (any(empty)) {
    warning("gg_partial_varpro: no available partial curve for ",
            paste(sQuote(names(shown)[empty], FALSE), collapse = ", "),
            "; partialpro() could not fit it, so its panel will be empty.",
            call. = FALSE)
  }
  invisible(NULL)
}

#' @keywords internal
.resolve_varpro_scale <- function(scale, family) {
  if (scale != "auto") return(scale)
  ## No fit means no family, and no family means no scale.  Say so: the y-axis
  ## silently falls back to the generic "Partial Effect" label, which is honest
  ## but is rarely the scale a reader wants.
  if (is.na(family) || is.null(family)) {
    warning("gg_partial_varpro: scale could not be resolved because the ",
            "fit family is unknown (no 'object' was supplied, or its ",
            "'family' element is missing); the y-axis will be labelled ",
            "'Partial Effect'. Pass object = <varpro fit> with a resolvable ",
            "family to get the probability scale, or set 'scale' ",
            "explicitly.", call. = FALSE)
    return("generic")
  }
  if (family == "surv")  return("surv")    # bounded survival default (3.3.0)
  if (family == "class") return("prob")    # probability default (3.3.0)
  "generic"   # regr or unknown
}

## Transform partialpro's (log-odds) values to the requested classification
## scale. Identity for everything except prob/odds, because the survival
## learners already return their own scale and the additive scales are raw.
#' @keywords internal
.scale_transform <- function(z, scale) {
  switch(scale,
    prob = stats::plogis(z),
    ## Elementwise only. On the categorical frame the values stay unaveraged,
    ## so "average first" has nothing to bite on and this matches `prob`; the
    ## two scales differ only on the continuous frame. See
    ## .varpro_column_summary().
    prob_typical = stats::plogis(z),
    odds = exp(z),
    ## Internal: S(tau) from .surv_learner(), per value. Used on the
    ## categorical frame; the continuous frame clamps after averaging, in
    ## .varpro_column_summary(). Plain "surv" stays the identity, because a
    ## precomputed part_dta carries only the label.
    surv_learner = .clamp_unit(z),
    z)
}

## partialpro smooths each case's S(tau) with an unbounded polynomial and swaps
## in the cohort-mean intercept, so the averaged curve can run past 1 where
## survival is near 1. Smoothing on the logit scale does not fix it: with the
## per-case intercept gone, the curve level then depends on how S = 0 and
## S = 1 are clamped. Clamping the result keeps the estimand.
#' @keywords internal
.clamp_unit <- function(z) {
  pmin(pmax(z, 0), 1)
}

## Bounded scales: probability (class), odds (class), survival probability.
## On these the absolute level curves convert and the centered `causal`
## contrast is not shown (it cannot share the axis).
#' @keywords internal
.is_bounded_scale <- function(scale) {
  scale %in% c("prob", "prob_typical", "odds", "surv", "surv_learner")
}

#' @keywords internal
.process_cat_var <- function(feat, feat_name, scale = "generic") {
  bounded  <- .is_bounded_scale(scale)
  ## Label each column of yhat.* by the value partialpro() evaluated it at:
  ## $xvirtual, in partialpro()'s own order (sorted values, or factor levels).
  ## unique(xorg) is the order values first appear in the sampled cases, which
  ## swapped "0" and "1", or shifted the levels, whenever that differed.
  levels_x <- feat$xvirtual
  if (is.null(levels_x)) {
    levels_x <- if (is.factor(feat$xorg)) levels(feat$xorg) else sort(unique(feat$xorg))
  }
  ## $xvirtual carries a factor's levels as character; keep xorg's level order
  ## (and ordered status) so the plot does not alphabetise them.
  if (is.factor(feat$xorg) && all(levels_x %in% levels(feat$xorg))) {
    levels_x <- factor(levels_x, levels = levels(feat$xorg),
                       ordered = is.ordered(feat$xorg))
  }
  n_cats   <- length(levels_x)
  cat_feat <- list()
  for (ind in seq(n_cats)) {
    cat_feat[[ind]] <- dplyr::bind_cols(
      parametric    = .scale_transform(feat$yhat.par[, ind],    scale),
      nonparametric = .scale_transform(feat$yhat.nonpar[, ind], scale),
      causal        = if (bounded) NA_real_ else feat$yhat.causal[, ind]
    )
    cat_feat[[ind]]$variable <- levels_x[ind]
    plt.df <- if (ind == 1L) cat_feat[[ind]] else
      dplyr::bind_rows(plt.df, cat_feat[[ind]])
  }
  plt.df$name <- feat_name
  plt.df
}

## The C-path reaches gg_partial_rfsrc(), whose signature is fixed -- it takes
## no '...'. So only the arguments it actually understands can be forwarded;
## anything else in '...' is partialpro vocabulary (cut, nsmp, ...) that would
## error as an unused argument. Warn rather than error: these were silently
## accepted before, and a hard failure on a previously-working call is a worse
## trade than a warning.
#' @keywords internal
.warn_varpro_cpath_dots <- function(dots) {
  nm <- names(dots)
  if (is.null(nm)) nm <- rep("", length(dots))
  ## Count the unnamed ones rather than filtering them away: an unnamed
  ## positional argument is still an argument we are ignoring, and a guard
  ## against silent drops must not itself drop silently.
  named   <- setdiff(nm[nzchar(nm)], "xvar.names")
  unnamed <- sum(!nzchar(nm))
  if (length(named) == 0L && unnamed == 0L) return(invisible(NULL))
  what <- c(named,
            if (unnamed > 0L)
              sprintf("%d unnamed argument%s", unnamed,
                      if (unnamed > 1L) "s" else ""))
  warning("gg_partial_varpro: scale = 'chf' computes partial dependence from ",
          "the rfsrc forest rather than varPro::partialpro(), so these ",
          "arguments do not apply and are ignored: ",
          paste(what, collapse = ", "), ".", call. = FALSE)
  invisible(NULL)
}

#' @keywords internal
.gg_partial_varpro_cpath <- function(object, scale, time, model,
                                     xvar.names = NULL) {
  rf           <- object$rf
  partial_type <- if (scale == "surv") "surv" else "chf"

  partial_time <- NULL
  if (!is.null(time)) {
    ti           <- rf$time.interest
    partial_time <- ti[which.min(abs(ti - time))]
  }

  ## Default to every reachable variable, as before; honor a requested subset
  ## when one is given. gg_partial_rfsrc() errors on a name the forest does not
  ## carry, so a bad request fails loudly here rather than being dropped.
  if (is.null(xvar.names)) xvar.names <- object$xvar.names

  pd <- gg_partial_rfsrc(rf,
                          xvar.names   = xvar.names,
                          partial.time = partial_time,
                          partial.type = partial_type)

  ## Prepend our class so S3 dispatch routes here first; NextMethod() falls
  ## through to plot.gg_partial_rfsrc for rendering.
  class(pd) <- c("gg_partial_varpro", class(pd))

  ## Guard nrow > 0: a C-path frame is empty when the variable is all-
  ## continuous or all-categorical, and `df$model <- scalar` errors on a
  ## 0-row data.frame ("replacement has 1 row, data has 0 rows").
  if (!is.null(model)) {
    if (is.data.frame(pd$continuous)  && nrow(pd$continuous)  > 0L)
      pd$continuous$model  <- model
    if (is.data.frame(pd$categorical) && nrow(pd$categorical) > 0L)
      pd$categorical$model <- model
  }

  attr(pd, "provenance") <- list(
    source     = "varPro",
    family     = object$family,
    ntree      = object$max.tree,
    n          = nrow(object$x),
    scale      = scale,
    rmst_tau   = time,
    xvar.names = object$xvar.names,
    path       = "C"
  )
  pd
}

## Collapse one partialpro matrix (observations x grid points) to one value per
## grid point.  The ORDER matters and is the whole difference between "prob"
## and "prob_typical".
##
##   prob          mean_i(plogis(z_i))   the mean predicted probability -- the
##                                       expected proportion of this cohort,
##                                       and the standard partial dependence
##                                       quantity on a probability scale.
##   prob_typical  plogis(mean_i(z_i))   the probability for a subject sitting
##                                       at the mean log-odds.
##
## plogis is concave above 0 and convex below it, so by Jensen these are not
## the same curve: "prob" is pulled toward 0.5 relative to "prob_typical", and
## the gap widens with the spread of per-subject log-odds.  On a heterogeneous
## cohort it is large: 0.13 under "prob_typical" against 0.35 under "prob" at
## a per-subject log-odds SD near 4 (see the roxygen). "prob" needs the
## per-case levels .anchor_varpro_levels() restores, or it collapses toward
## "prob_typical".
#' @keywords internal
.varpro_column_summary <- function(mat, scale) {
  if (identical(scale, "prob_typical")) {
    return(stats::plogis(colMeans(mat, na.rm = TRUE)))
  }
  ## Average, then clamp: clamping each case first would pull the mean down
  ## wherever some cases overshoot. See .clamp_unit().
  if (identical(scale, "surv_learner")) {
    return(.clamp_unit(colMeans(mat, na.rm = TRUE)))
  }
  colMeans(.scale_transform(mat, scale), na.rm = TRUE)
}
