# Partial dependence data from a varPro model

[`varPro::partialpro`](https://www.randomforestsrc.org/reference/partialpro.html)
returns one list, with continuous and categorical predictors mixed
together. This function splits that list into two tidy data frames, one
for each kind, and resolves the y-axis label the plot method will use.

*Deprecated.* `gg_partialpro()` has been superseded by
`gg_partial_varpro()` and is now a thin alias for it. It will be removed
in a future release; use `gg_partial_varpro()` directly.

## Usage

``` r
gg_partial_varpro(
  part_dta = NULL,
  object = NULL,
  scale = c("auto", "prob", "prob_typical", "odds", "logodds", "rmst", "surv",
    "mortality", "chf"),
  time = NULL,
  nvars = NULL,
  cat_limit = 10,
  model = NULL,
  ...
)

gg_partialpro(
  part_dta,
  object = NULL,
  scale = c("auto", "prob", "prob_typical", "odds", "logodds", "rmst", "surv",
    "mortality", "chf"),
  time = NULL,
  nvars = NULL,
  cat_limit = 10,
  model = NULL,
  ...
)
```

## Arguments

- part_dta:

  Partial plot data from
  [`varPro::partialpro`](https://www.randomforestsrc.org/reference/partialpro.html).
  Each element must contain `xvirtual`, `xorg`, `yhat.par`,
  `yhat.nonpar`, and `yhat.causal`. Supply at least one of `part_dta` or
  `object`.

- object:

  A fitted `varpro` object, the forest the partial data came from. When
  supplied it provides the provenance metadata, and when `part_dta` is
  `NULL` it is passed to `varPro::partialpro(object)` for you. Required
  when `scale %in% c("surv","chf")`.

- scale:

  Character; the y-axis scale. One of `"auto"` (default), the
  classification scales `"prob"` / `"prob_typical"` / `"odds"` /
  `"logodds"`, or the survival scales `"rmst"` / `"surv"` /
  `"mortality"` / `"chf"`. With `"auto"`: classification fits resolve to
  `"prob"` (probability of the target class) and survival fits to
  `"surv"` (survival probability at a default horizon \\\tau\\); see
  **Details**.

- time:

  Numeric; the evaluation time point. Required when `scale = "rmst"`
  (the RMST horizon \\\tau\\), where it now *drives* the partial
  computation through an RMST(\\\tau\\) learner (see **Details**), not
  just the axis label. Optional when `scale = "surv"`: it is the horizon
  \\\tau\\ of the \\S(\tau)\\ learner, read at the nearest value in
  `object\$rf\$time.interest`; if `NULL`, \\\tau\\ defaults to the
  median follow-up time, with a message. Optional when `scale = "chf"`:
  if supplied it is snapped to the nearest value in
  `object\$rf\$time.interest` and used for both computation and axis
  labeling; if `NULL`, three quartile time points from `time.interest`
  are used (see
  [`gg_partial_rfsrc`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md)).

- nvars:

  Integer; how many variables to keep, selected as the top `nvars` **by
  varPro importance** when `object` is supplied (falling back to the
  incoming `part_dta` list order otherwise). Defaults to every variable
  in `part_dta`. See **Details**.

- cat_limit:

  Integer; a variable with `length(xvirtual) <= cat_limit` is treated as
  categorical. Default `10`.

- model:

  Character; a label tacked onto every row, handy when you are combining
  results from several models in one figure.

- ...:

  Forwarded to
  [`partialpro`](https://www.randomforestsrc.org/reference/partialpro.html)
  on the object-driven path (when `part_dta` is `NULL`). Use this to
  control which variables are computed (e.g. `xvar.names` or `nvar`) or
  to tune the isolation-forest UVT step (`cut`, `nsmp`). Without it,
  `partialpro` falls back to `varPro::get.topvars(object)`, which can
  return few or no variables for some fits (yielding empty
  `continuous`/`categorical` frames). A name you pass in `xvar.names`
  that the fit cannot reach is dropped by `partialpro`, so you can ask
  for twelve variables and get ten; `partialpro` warns and names the
  missing ones. See **Details**. Ignored, with a warning, when
  `part_dta` is supplied. With `scale = "chf"` the work goes through
  [`gg_partial_rfsrc`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md)
  rather than `partialpro`, so `xvar.names` is honored but the
  `partialpro`-only arguments (`cut`, `nsmp`) do not apply and are
  ignored with a warning.

## Value

A named list of class `"gg_partial_varpro"` with elements:

- continuous:

  data.frame with columns `variable`, `parametric`, `nonparametric`,
  `causal`, `name` (and optionally `model`).

- categorical:

  data.frame with the same columns, one row per observation per category
  level.

A `"provenance"` attribute carries `source`, `family`, `ntree`, `n`,
`scale`, `rmst_tau`, `xvar.names`, and `path`.

A `gg_partial_varpro` object (see `gg_partial_varpro`).

## Details

**Which variables you actually get:** `varpro` screens twice before
anything reaches partial dependence. The split-weight screen decides
which predictors are worth guiding the trees with, and what survives it
lands in `object$xvar.names`;
[`varPro::get.topvars`](https://www.randomforestsrc.org/reference/utilities_internal.html)
then ranks a shorter list out of that. So the design matrix, the
reachable set, and the default list are three different sizes; a fit on
45 predictors might carry 26 in `object$xvar.names` and 15 in
`get.topvars`. `partialpro` can only reach the middle one. How much gets
screened off depends on the data and the fit, so check rather than
assume: `length(object$xvar.names)` against `ncol(object$x)` tells you
where you stand.

This bites when you bring a variable list in from somewhere else, say
the top names off an `rfsrc` VIMP ranking. `partialpro` intersects your
`xvar.names` with what it can reach and keeps the overlap, so a request
for twelve variables can come back with ten. It is the intermittent kind
of trap: a top-10 list may come back whole while a top-12 list loses
two. `partialpro` warns and names what it dropped, but only after the
isolation-forest work is done. A quick
`setdiff(my_names, object$xvar.names)` answers the same question before
you spend the computation.

For a complete view, fit with both screens off:
`varPro::varpro(..., sparse = FALSE, split.weight = FALSE)`.
`split.weight = FALSE` is the one that lifts the ceiling. It puts every
predictor in `object$xvar.names`, so partial dependence can reach them
all, and it leaves a strong variable's curve where it was.
`sparse = FALSE` does the smaller thing, deepening
[`varPro::get.topvars`](https://www.randomforestsrc.org/reference/utilities_internal.html)
so the reported ranking shows its tail rather than the screened top.
Both are varPro's own arguments, and its defaults (both `TRUE`) go the
other way, toward the screened set; keep the defaults when that sparser
set is what you want. `nvar` is not the knob here; it only caps how much
gets reported.

**Which rows you actually get:** varPro has no imputation. Every entry
point opens by growing a one-node stump through
[`randomForestSRC::rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html)
to settle the family and hand back cleaned data, and that call takes
`rfsrc`'s default `na.action = "na.omit"`. Any case with a missing
value, in a predictor or in the outcome, is deleted before the fit. What
you are told about it depends on the varPro version. Before 3.2.2 the
deletion is silent: no warning, no message, and
`na.action = "na.impute"` passed to
[`varPro::varpro`](https://www.randomforestsrc.org/reference/varpro.html)
lands in `...`, never reaches the stump, and is discarded without
remark. From 3.2.2, `varpro` warns with the input, omitted and retained
counts, records them in `object$model.info$observations`, and stops with
an error on `na.action` (or any other argument it does not recognise)
instead of ignoring it. The rows are deleted either way; 3.2.2 makes the
deletion visible.

The loss compounds across predictors rather than adding up. At 5%
missing per column, independently, retention is \\0.95^p\\: 60% of rows
at 10 predictors, 36% at 20, 8% at 50. On a wide clinical frame a little
missingness everywhere can delete most of the cohort. Before 3.2.2
nothing in the fit records it: `object$rf$n` is the count *after*
deletion and no original is kept, so neither you nor this package can
recover the number from the object. On any version, check before you
fit: `nrow(dta)` against `sum(complete.cases(dta))`.

**Imputing first, without inventing outcomes:**
[`varPro::roughfix`](https://www.randomforestsrc.org/reference/utilities_internal.html)
does mean and modal fill,
[`randomForestSRC::impute`](https://www.randomforestsrc.org//reference/impute.rfsrc.html)
does the forest-based job, and varPro's own help pages use the latter.
Both fill **every** column they are handed, the outcome included, so
where the outcome is itself missing they manufacture it, and the release
rules are then fit partly to invented responses. Put the observed
outcome back and drop the cases that never had one:


    imp   <- randomForestSRC::impute(y ~ ., data = dta)
    imp$y <- dta$y                    # restore the observed outcome
    imp   <- imp[!is.na(imp$y), ]     # drop cases with no real outcome

That is von Hippel's impute-then-delete: keep the outcome in the
imputation model, since leaving it out attenuates the associations
varPro is looking for, then discard the cases whose outcome was imputed,
which carry no information about the response. Only the deletion step
depends on having missing outcomes; the imputation matters whenever a
*predictor* is missing. Two cautions. Imputing with the outcome stamps
its signal into the filled predictor cells, which is right for a single
fit but crosses fold boundaries in
[`varPro::cv.varpro`](https://www.randomforestsrc.org/reference/cv.varpro.html);
impute inside the folds if the selection error has to mean anything. And
a completed frame is one dataset, not many, so the curves here carry no
uncertainty from the imputation; read them as conditional on it.

**`nvars` selects by importance, not by list position:** when `object`
is supplied, the variables in `part_dta` are first reordered by their
rank in `varPro::get.topvars(object)`, and `nvars` then keeps the top
`nvars` of *that* ordering, not the first `nvars` elements as they
arrived. `get.topvars()` typically ranks far fewer variables than
`part_dta` contains; any variable it does not rank keeps its incoming
order and is appended after the ranked block, so nothing is ever dropped
from consideration, only reordered. The returned `continuous$name` /
`categorical$name` column is a `factor` whose levels follow this same
importance order (raw list order when no `object` was supplied), so
facet panels and legend entries sort by importance rather than
alphabetically.

**Scale detection:** with `scale = "auto"` and an `object` in hand, the
scale resolves to `"surv"` for a survival forest, `"prob"` for a
classification forest and `"generic"` for a regression forest. We do not
read an RMST horizon \\\tau\\ off the `varpro` object. Before varPro
3.2.2 there is none to read; from 3.2.2 one is recorded only when
`varpro` itself was fit with an `rmst` horizon. So RMST output requires
you to pass `scale = "rmst", time = tau` explicitly.

**RMST partial dependence (scale = "rmst"):**
[`varPro::partialpro`](https://www.randomforestsrc.org/reference/partialpro.html)
has no time argument, so its default survival learner returns ensemble
mortality at every horizon. Before varPro 3.2.2 a horizon passed through
`...` is silently dropped, and multi-horizon plots built that way differ
only by Monte-Carlo noise, not by \\\tau\\; from 3.2.2 `partialpro`
stops with an error instead. To get a genuine RMST(\\\tau\\) curve,
`scale = "rmst"` supplies `partialpro` a `learner` that returns
\\\mathrm{RMST}(\tau)=\int_0^\tau S(t)\\dt\\ from the survival forest,
so the curve actually depends on \\\tau\\. This path **recomputes** from
`object`, so it needs `object` (a survival fit) with `part_dta = NULL`;
a precomputed `part_dta` can only be relabeled, and `gg_partial_varpro`
warns when you try. A \\\tau\\ beyond the model's largest event time is
truncated there (with a warning), since \\S(t)\\ cannot be extrapolated.

**Classification scale (scale = "prob"/"odds"/"logodds"):**
[`varPro::partialpro`](https://www.randomforestsrc.org/reference/partialpro.html)
returns classification effects as *log-odds* of the target class.
`scale = "prob"` (the classification default) back-transforms to
probability \\P(Y = \mathrm{target})\\, `"odds"` to the odds, and
`"logodds"` keeps the raw scale. The back-transform is applied per
observation *before* averaging, so the curve is the mean predicted
probability, not the probability of the mean log-odds.

**Restoring each subject's level (scale = "prob"):** `partialpro` fits
each subject's curve separately but returns every row at the cohort-mean
intercept, keeping only the subject's own slope. On the log-odds scale
that sets every subject to the average log-odds, and averaging
per-subject probabilities then no longer gives the expected proportion.
So for `"prob"`, `gg_partial_varpro` shifts each subject's curve to pass
through that subject's own out-of-bag log-odds at its observed value of
the variable, and then back-transforms and averages. The shape
`partialpro` fitted is unchanged. This needs `object`, the
classification fit, and is recorded as `anchored` in the provenance.
Without `object`, or when `...` passes `partialpro` a custom `learner`
or `newdata`, the curve is left as `partialpro` returned it (with a
warning when `object` is missing). A precomputed `part_dta` is anchored
whenever `object` is supplied, which assumes it came from
`partialpro(object)` with its default learner; a `part_dta` built with
your own learner should be passed with `scale = "logodds"` instead. A
subject that was never out of bag takes its in-bag prediction as its
anchor. Binary variables are never shifted, because `partialpro` already
returns per-subject levels for them. The `causal` contrast is shown only
on `"logodds"` (see
[`plot.gg_partial_varpro`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_partial_varpro.md)).

**Two probability scales, and why they disagree (scale = "prob" vs
"prob_typical"):** `partialpro` returns a matrix of per-subject
log-odds, one row per observation and one column per grid point.
Collapsing it to a curve takes an average and a back-transform, and the
*order* of those two steps is a modelling choice, not a detail:

\$\$\mathrm{prob}(x) = \frac{1}{n}\sum_i \mathrm{logit}^{-1}(z_i(x))
\qquad \mathrm{prob\\typical}(x) = \mathrm{logit}^{-1}\\\left(
\frac{1}{n}\sum_i z_i(x)\right)\$\$

`"prob"` (the classification default) transforms per observation and
then averages, so the curve is the **mean predicted probability**, the
expected proportion of this cohort, and the standard partial dependence
quantity on a probability scale. `"prob_typical"` averages on the
log-odds scale and then transforms once, giving the probability for a
**subject sitting at the mean log-odds**.

These are different estimands and they do not agree.
\\\mathrm{logit}^{-1}\\ is concave above zero and convex below it, so by
Jensen's inequality `"prob"` is pulled toward \\0.5\\ relative to
`"prob_typical"`, at both ends of the curve. The gap widens with the
spread of per-subject log-odds, and on a heterogeneous cohort it is not
small. In a simulation where a second variable spreads the subjects'
log-odds to an SD near 4, one point reads \\0.13\\ under
`"prob_typical"` and \\0.35\\ under `"prob"`, against a true partial
dependence of \\0.38\\. Before the level restoration described above,
`"prob"` read \\0.14\\ there: with every subject at the mean log-odds,
the two scales nearly coincide. `"prob_typical"` uses `partialpro`'s
values as returned.

Which to report is a question about the claim, not about the code. If
the sentence is "what fraction of these patients would wean", that is
`"prob"`. If it is "what would we predict for a typical patient", that
is `"prob_typical"`, while remembering that the mean-log-odds subject
need not resemble anyone in the data. A figure captioned as a percentage
of patients wants `"prob"`.

The distinction applies only to the `continuous` frame. The
`categorical` frame keeps its values unaveraged so the plot method can
draw boxplots, so there is no averaging order to choose and the two
scales return the same numbers there.

**Survival probability (scale = "surv"):** `scale = "surv"` (the
survival default) computes \\S(\tau \mid x)\\ through `partialpro` (the
same UVT engine as mortality and RMST), bounded in \\\[0, 1\]\\.
`partialpro` smooths each case's \\S(\tau)\\ with an unbounded
polynomial, so where survival is near 1 the averaged curve can run
slightly past it; the curve is clamped to \\\[0, 1\]\\ after averaging,
and the categorical frame per value. The curve is still the average of
the smoothed per-case \\S(\tau)\\, with only impossible values changed.
When `time` is not supplied, \\\tau\\ defaults to the **median follow-up
time** of the fit, a data-driven horizon that is always in the model's
own time units, so it cannot be mis-specified the way a hand-typed
\\\tau\\ can. The resolved \\\tau\\ is reported in a message and the
axis label; pass `time = tau` to choose another. `scale = "mortality"`
keeps the unbounded ensemble-mortality score as an explicit opt-in.

**Ensemble mortality (scale = "mortality"):** here the y-axis is
*ensemble mortality*, the expected number of events a subject would see
if they were exposed to the study-average cumulative hazard. It is the
same quantity as the `rfsrc` `predicted` value for survival forests
(Ishwaran, Kogalur, Blackstone & Lauer, 2008 <doi:10.1214/08-AOAS169>).
This is an **unbounded relative-risk score**, *not* a survival
probability and not \\1 - S(t)\\; don't read it as one. For a bounded,
time-anchored survival summary, use `scale = "rmst", time = tau`
(restricted mean survival time, in the time units of the outcome) or
`scale = "surv"` / `"chf"`.

Arguments are documented on `gg_partial_varpro`; this alias shares its
formals and forwards every argument unchanged.

## What partialpro is doing

A partial dependence curve answers the question, "if I hold a single
variable at a grid of values and average out everything else, how does
the model's prediction move?" That is the same question `rfsrc` partial
dependence answers. What
[`varPro::partialpro`](https://www.randomforestsrc.org/reference/partialpro.html)
adds is two wrinkles that are worth understanding before you read the
curves.

First, `partialpro` filters the partial grid through an isolation forest
(Unlimited Virtual Twins, or UVT) so that unlikely combinations of the
focal variable with the rest of the data are downweighted. The `rfsrc`
version, by contrast, averages over the full marginal grid regardless of
plausibility. So when a covariate is highly correlated with others, the
two methods can disagree, and `partialpro`'s curve is the one restricted
to the data manifold.

That isolation forest is worth one note. `partialpro` grows it with
[`varPro::isopro`](https://www.randomforestsrc.org/reference/isopro.html),
whose `method` defaults to `"unsupv"`, a forest with no outcome.
`randomForestSRC` then passes a zero-length `yvar.wt` into its native
code and decrements that pointer (`entry.c:184`), which is undefined
behaviour and is reported by UBSAN builds. It is benign in practice (the
pointer is formed but never dereferenced), and it is an upstream issue
rather than one this package can fix (`ggRandomForests` is pure R); it
is tracked as `kogalur/randomForestSRC` issue \#477. Passing
`method = "rnd"` through to `partialpro` avoids the unsupervised grow
entirely, which is what this package's own tests and examples do.

Second, `partialpro` fits a local polynomial model to the predicted
values rather than just plotting their mean. That gives three parallel
curves per variable, stored as `yhat.par`, `yhat.nonpar`, and
`yhat.causal`, which the plot method overlays so you can see whether a
smooth parametric story and the raw forest predictions are telling you
the same thing.

Interpretation of the y-axis depends on the outcome (per
[`varPro::partialpro`](https://www.randomforestsrc.org/reference/partialpro.html)):
response scale for regression, log-odds of the target class for
classification, and either ensemble mortality (default) or RMST (if the
original `varpro` call set `rmst`) for survival.

## What's in the output

We split `partialpro`'s mixed list into two tidy data frames so the plot
method does not have to. A variable with more than `cat_limit` distinct
grid points goes into `$continuous`, one row per grid point with the
column means of `yhat.par`, `yhat.nonpar`, and `yhat.causal` stored as
`parametric`, `nonparametric`, and `causal`. A variable at or below
`cat_limit` goes into `$categorical`, one row per observation per
category level, carrying the same three columns unaveraged so the plot
method can draw boxplots. Path C (`scale = "chf"`) takes a different
route: we hand the underlying `rfsrc` forest to `gg_partial_rfsrc` so
you get a cumulative-hazard curve on the usual rfsrc scale instead. That
route takes `gg_partial_rfsrc`'s defaults: the grid of each continuous
predictor spans its 5th to 95th percentile (`trim = 0.05`), and the plot
draws a rug of the training values within each curve's range.
`scale = "surv"` stays on the `partialpro` path, through an \\S(\tau)\\
learner (see **Details**).

## What you use this for

- read the marginal shape of a relationship the varpro model found
  important: monotone, threshold, U-shape, flat;

- compare the three partialpro estimators on the same variable and flag
  the ones where parametric and nonparametric disagree, those are the
  candidates for closer inspection;

- report a survival partial dependence on the probability or
  cumulative-hazard scale (`scale = "surv"` or `"chf"`) rather than the
  unbounded mortality scale.

A varpro partial dependence curve is a description of the model, not a
causal effect. The `causal` column is varpro's local estimator, not a
structural causal claim about the data-generating process.

## Factors, bands and small data

varPro one-hot encodes a factor, so a factor `stage` becomes the terms
`stage1`, `stage2`, ..., and `partialpro()` looks terms up by those
names (pass `xvar.names = "stage4"`, not `"stage"`). Each level is
partialled on its own, every case set to 0 and to 1 on that level.
`partialpro()` leaves the factor's other level columns as they were, so
for a factor with three or more levels some of those cases hold two
levels at once; this is upstream behaviour in
[`varPro::partialpro()`](https://www.randomforestsrc.org/reference/partialpro.html).
Two-level factors, stored as a single 0/1 column, are not affected. To
check a multi-level factor, use
[`gg_partial_rfsrc`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md),
which sets the factor itself to each level.

The spread across cases is not a confidence interval. It shows how much
cases differ under one fitted forest; varPro's is narrower still because
`partialpro()` gives every case the cohort-mean intercept. To see how
uncertain the curve is, refit on subsamples. The [varPro on small or
sparse
data](https://ehrlinger.github.io/ggRandomForests/articles/varpro-small-data.html)
article shows both.

## References

von Hippel PT (2007). Regression with missing Ys: An improved strategy
for analyzing multiply imputed data. *Sociological Methodology*,
**37**(1), 83–117.
[doi:10.1111/j.1467-9531.2007.00180.x](https://doi.org/10.1111/j.1467-9531.2007.00180.x)
.

Ishwaran H, Kogalur UB, Blackstone EH, Lauer MS (2008). Random survival
forests. *The Annals of Applied Statistics*, **2**(3), 841–860.
[doi:10.1214/08-AOAS169](https://doi.org/10.1214/08-AOAS169) .

Ishwaran H, Blackstone EH (2025). Harnessing the power of virtual
(digital) twins: Graphical causal tools for understanding patient and
hospital differences. *Computational and Structural Biotechnology
Journal*, **28**, 312.

## See also

[`plot.gg_partial_varpro`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_partial_varpro.md),
[`gg_varpro`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md),
[`gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md),
`gg_partialpro` (deprecated),
[`gg_partial_rfsrc`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md),
[`varpro_feature_names`](https://ehrlinger.github.io/ggRandomForests/reference/varpro_feature_names.md)

`gg_partial_varpro`

## Examples

``` r
set.seed(42)
n_obs <- 30; n_pts <- 15
mock_data <- list(
  age = list(
    xvirtual    = seq(30, 80, length.out = n_pts),
    xorg        = sample(seq(30, 80, by = 5), n_obs, replace = TRUE),
    yhat.par    = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
    yhat.nonpar = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
    yhat.causal = matrix(rnorm(n_obs * n_pts), nrow = n_obs)
  ),
  sex = list(
    xvirtual    = c(0, 1),
    xorg        = sample(c(0, 1), n_obs, replace = TRUE),
    yhat.par    = matrix(rnorm(n_obs * 2), nrow = n_obs),
    yhat.nonpar = matrix(rnorm(n_obs * 2), nrow = n_obs),
    yhat.causal = matrix(rnorm(n_obs * 2), nrow = n_obs)
  )
)
## The two probability scales differ by the ORDER of averaging and
## back-transform, and disagree whenever subjects are heterogeneous.
## Mock data has no fit, so "prob" cannot restore subject levels and warns.
pa <- suppressWarnings(gg_partial_varpro(mock_data, scale = "prob"))
pt <- gg_partial_varpro(mock_data, scale = "prob_typical")
head(data.frame(prob = pa$continuous$parametric,
                prob_typical = pt$continuous$parametric))
#>        prob prob_typical
#> 1 0.4958844    0.4826433
#> 2 0.5369944    0.5370850
#> 3 0.4503772    0.4409043
#> 4 0.4901751    0.4913387
#> 5 0.4713283    0.4660901
#> 6 0.4976647    0.5054140

result <- gg_partial_varpro(mock_data, scale = "logodds")
head(result$continuous)
#> # A tibble: 6 × 5
#>   variable parametric nonparametric  causal name 
#>      <dbl>      <dbl>         <dbl>   <dbl> <fct>
#> 1     30      -0.0695       -0.120   0.436  age  
#> 2     33.6     0.149        -0.477   0.0438 age  
#> 3     37.1    -0.237        -0.270   0.0531 age  
#> 4     40.7    -0.0346       -0.0673 -0.0482 age  
#> 5     44.3    -0.136         0.171   0.176  age  
#> 6     47.9     0.0217        0.0159  0.119  age  
head(result$categorical)
#> # A tibble: 6 × 5
#>   parametric nonparametric causal variable name 
#>        <dbl>         <dbl>  <dbl> <fct>    <fct>
#> 1      0.850       -0.0338  0.751 0        sex  
#> 2      1.76        -0.901  -0.829 0        sex  
#> 3      0.846       -1.18    0.710 0        sex  
#> 4     -0.545       -0.448   0.950 0        sex  
#> 5      0.255        0.559  -0.579 0        sex  
#> 6      0.299        0.0931 -1.23  0        sex  

# \donttest{
## The object-driven path: hand gg_partial_varpro() the varpro fit and let
## it call partialpro() for you.  This is where the reachability ceiling
## shows up (see Details).
set.seed(42)
vp <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 50)

## Three different sizes.  partialpro() can only reach the second.
ncol(vp$x)                    # predictors in the data
#> [1] 10
length(vp$xvar.names)         # what the fit reaches
#> [1] 7
length(varPro::get.topvars(vp))   # the default when xvar.names is absent
#> [1] 4

## Say these came from an rfsrc VIMP ranking.  Check what the fit cannot
## reach before you spend the computation -- this is the habit worth having.
wanted <- c("wt", "hp", "qsec", "vs")
setdiff(wanted, vp$xvar.names)
#> [1] "qsec"

## Ask anyway and partialpro() warns, naming what it dropped.
## (method = "rnd" is passed through to partialpro(); see the note on
## isolation-forest method in Details.)
pd <- gg_partial_varpro(object = vp, xvar.names = wanted,
                        method = "rnd")
#> Warning: partialpro(): skipping xvar.names not found in object$xvar.names: qsec

## Refitting without the split-weight screen reaches every predictor.
vp_all <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 50,
                         split.weight = FALSE)
length(vp_all$xvar.names)
#> [1] 10
setdiff(wanted, vp_all$xvar.names)   # empty; nothing to drop
#> character(0)
# }
```
