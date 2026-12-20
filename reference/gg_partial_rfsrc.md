# Partial dependence data from an rfsrc model

A partial dependence curve marginalizes the forest's prediction over all
other predictors: for each evaluation point of the target variable, the
forest scores every training observation with that value substituted in,
then averages the result. What you get is the average effect of the
target variable after "integrating out" the rest, a curve that would be
flat if the variable carried no signal.

## Usage

``` r
gg_partial_rfsrc(
  rf_model,
  xvar.names = NULL,
  xvar2.name = NULL,
  newx = NULL,
  partial.time = NULL,
  partial.type = c("surv", "chf", "mort"),
  cat_limit = 10,
  n_eval = 25,
  trim = 0.05,
  band = FALSE,
  B = 100,
  subratio = NULL
)
```

## Arguments

- rf_model:

  A fitted
  [`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html)
  object.

- xvar.names:

  Character vector of predictor names for which partial dependence
  should be computed. Must be a subset of `rf_model$xvar.names`.

- xvar2.name:

  Optional single character name of a grouping variable in `newx`. When
  supplied, partial dependence is computed separately for each unique
  value of this column in `newx`, with the variable held at that value
  for every training observation, and a `grp` column is appended. For a
  continuous variable, set `newx[[xvar2.name]]` to a short grid first,
  since every distinct value costs one more
  [`partial.rfsrc()`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
  call for each variable in `xvar.names`. A factor keeps its level
  labels in `grp`, as a factor in the model's level order.

- newx:

  Optional `data.frame` that sets the evaluation grid, not the data
  being averaged over. Each of `xvar.names` is evaluated at the quantile
  grid (or unique levels) of its column in `newx`, and `xvar2.name`
  takes its values from the same place. The average is always taken over
  the training data held in `rf_model` (see
  [`partial.rfsrc`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)),
  so overwriting any other column of `newx` has no effect on `yhat`; to
  hold a second variable fixed, pass it as `xvar2.name`. Defaults to
  `rf_model$xvar`. All column names must match `rf_model$xvar.names`.

- partial.time:

  Numeric vector of desired time points for survival forests (ignored
  for regression/classification). Values are automatically snapped to
  the nearest entry in `rf_model$time.interest`; see the **Survival
  forests** section below. When `NULL` (default), three quartile points
  of `time.interest` are used. Has no effect with
  `partial.type = "mort"`.

- partial.type:

  Character; type of predicted value for survival forests, passed
  through to
  [`partial.rfsrc`](https://www.randomforestsrc.org//reference/partial.rfsrc.html).
  One of `"surv"` (default), `"chf"`, or `"mort"`. Ignored for
  non-survival forests.
  [`partial.rfsrc()`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
  requires a non-`NULL` value for survival families; supplying it here
  avoids a cryptic “argument is of length zero” error from the
  underlying C code.

- cat_limit:

  Variables with fewer than `cat_limit` unique values in `newx` are
  treated as categorical; all others are continuous. Defaults to 10.

- n_eval:

  Number of evaluation points for continuous variables. Instead of
  passing all observed values (which can be slow, especially for
  survival forests), continuous predictors are evaluated on a quantile
  grid of this many points. Categorical variables always use all unique
  levels. Defaults to 25.

- trim:

  Fraction of each tail of a continuous predictor to leave out of its
  evaluation grid. The grid runs from the `trim` to the `1 - trim`
  quantile of the training data, rather than from its minimum to its
  maximum, where each end point rests on a single observation. The
  default, 0.05, spans the 5th to 95th percentile; `trim = 0` restores
  the full observed range. Must be at least 0 and below 0.5. Categorical
  predictors are not trimmed, and neither is a grid you supply through
  `newx`: its values are used as given. A variable so concentrated that
  trimming would leave fewer than two distinct values keeps its full
  range.

- band:

  Logical; when `TRUE`, add a pointwise 95\\ to each continuous curve.
  See the **Confidence bands** section. Defaults to `FALSE`.

- B:

  Number of subsample forests grown for the band. 100, the
  [`subsample`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
  default, is enough for a report; 25 to 50 shows the band's shape for a
  first look.

- subratio:

  Fraction of the training observations in each subsample. `NULL`
  (default) uses the
  [`subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
  rule: \\e^{-1}\\ (about 0.37) up to 1000 observations, and
  \\e^{-1}\sqrt{1000/n}\\ above. Must lie above 0 and at most 0.5.

## Value

A named list with two elements:

- continuous:

  A `data.frame` with columns `x` (numeric), `yhat`, `name` (variable
  name), and optionally `grp` (the level of `xvar2.name`) and `time`
  (survival forests with `partial.type` `"surv"` or `"chf"`) for all
  continuous predictors. With `band = TRUE` it also carries `se`,
  `lower` and `upper`.

- categorical:

  A `data.frame` with the same columns but `x` kept as a `factor`
  (levels in the model's level order, not alphabetical), for
  low-cardinality predictors. Unlike `continuous`, it is not averaged:
  there is one row per training observation per level (and per time
  point), so
  [`plot.gg_partial_rfsrc`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_partial_rfsrc.md)
  draws it as box plots. Average `yhat` within `x` for the partial
  dependence value.

The training values of each continuous predictor are kept in the
`"observed"` attribute (columns `name` and `x`), for the rug
[`plot.gg_partial_rfsrc`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_partial_rfsrc.md)
draws.

## Details

This function builds those curves for one or more predictors by calling
[`partial.rfsrc`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
and then tidy-stacking the results into separate data frames for
continuous and categorical variables. Unlike
[`gg_partial`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial.md)
(which wraps `plot.variable`), you pass the fitted `rfsrc` object
directly, with no intermediate `plot.variable` step.

For survival forests, the marginalized quantity depends on
`partial.type`: survival probability (`"surv"`), cumulative hazard
function (`"chf"`), or expected mortality (`"mort"`). You can request
the curve at one or more time horizons via `partial.time`; the resulting
data have a `time` column so the plot layers them as separate colored
lines. Mortality is the exception: it is summed over every event time,
so `partial.time` has no effect on it and the data carry no `time`
column.

## Note

For survival forests this function defaults to `partial.type = "surv"`,
so `yhat` is a survival probability on \\\[0, 1\]\\.
[`gg_partial`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial.md)
wraps
[`randomForestSRC::plot.variable`](https://www.randomforestsrc.org//reference/plot.variable.rfsrc.html)
instead, which defaults to `surv.type = "mort"` and therefore yields
*mortality* (an expected event count). The two entry points consequently
report different quantities by default; check the y-axis label, which
each records on the returned object.

## Survival forests and `partial.time`

[`partial.rfsrc`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
expects every value in `partial.time` to be an exact member of the
model's `time.interest` vector, the unique observed event times stored
in the fitted object. Pass an arbitrary time, even a plausible one such
as `c(1, 3)` for a study measured in years, and you get a C-level
prediction error from inside `partial.rfsrc`.

`gg_partial_rfsrc` takes care of this: every element of `partial.time`
is silently snapped to its nearest `time.interest` value before the
call. To target a specific follow-up horizon, find the closest grid
point yourself and pass it explicitly:


    ti  <- rf_model$time.interest
    t1  <- ti[which.min(abs(ti - 1))]   # nearest to 1 year
    pd  <- gg_partial_rfsrc(rf_model, xvar.names = "x", partial.time = t1)

The snap is silent, and it matters most before the first event: every
request earlier than the first event time returns that first event's
curve, so partials at, say, 10, 30 and 60 days come back identical in a
sample whose first death is later. Check the `time` column of the
result, and choose horizons after the first event.

## Logical predictor columns

[`partial.rfsrc`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
does not handle `logical` predictor columns correctly in survival
forests (randomForestSRC \<= 3.5.1). If your training data contains
binary 0/1 columns, convert them to
[`factor`](https://rdrr.io/r/base/factor.html) rather than `logical`
before fitting the model.

## Confidence bands

With `band = TRUE` the forest is grown again on `B` subsamples of the
training data, each drawn without replacement and holding a fraction
`subratio` of the observations, as
[`subsample`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
draws them: within event status for a survival forest and within class
for a classification forest. Every subsample forest keeps the full
forest's settings, and its partial dependence is evaluated on the full
forest's grid, at the same time horizons. The standard error at each
grid point is a subsampling estimate, scaled by the subsample fraction
and centered at the full forest: the estimate
[`subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
reports for variable importance as `se.jk.Z`, which Ishwaran and Lu
(2019) call a delete-d jackknife, \$\$SE = \sqrt{\frac{r}{B} \sum_b
(\hat{f}\_b(x) - \hat{f}(x))^2},\$\$ where \\r\\ is `subratio`,
\\\hat{f}\\ the full forest's curve and \\\hat{f}\_b\\ the \\b\\th
subsample forest's. The band is \\\hat{f}(x) \pm 1.96\\SE\\.

The band is a nominal 95\\ it describes the uncertainty at each value of
the variable on its own, and the whole curve lies inside it less often
than that. It describes the forest's partial dependence estimate, not
the true effect of the variable. Two effects pull its width in opposite
directions. The textbook delete-d jackknife scales by \\m/(n - m)\\,
about 0.58 at the default `subratio`, not by \\r = m/n\\, about 0.37, so
before centering this standard error is about 0.8 of that one. Centering
at the full forest adds the squared difference between the subsample
forests' mean curve and the full curve, and part of that difference is
bias: forests grown on fewer observations give smoother curves. Whether
the two cancel has not been checked; no coverage guarantee has been
established for partial dependence.

The cost is about `B * subratio` fits of the full forest, plus one
[`partial.rfsrc()`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
call per variable per subsample. Bands are drawn for continuous
predictors only, and only for regression, classification and (single
event) survival forests, without `xvar2.name`. For a survival forest, a
subsample forest holds only the event times in its subsample, so each
horizon is read at its last event time at or before that horizon, never
a later one; before its first event, survival is 1 and the CHF 0.
Mortality (`partial.type = "mort"`) has no band: it sums the cumulative
hazard over the event times, so it scales with the number of events, and
a subsample forest, holding about `subratio` of them, reports a curve on
a different scale. A subsample whose refit fails is dropped, with a
warning, and the band rests on the rest.

## References

Ishwaran H. and Lu M. (2019). Standard errors and confidence intervals
for variable importance in random forest regression, classification, and
survival. *Statistics in Medicine*, 38(4), 558–582.
[doi:10.1002/sim.7803](https://doi.org/10.1002/sim.7803) .

## See also

[`gg_partial`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial.md),
[`partial.rfsrc`](https://www.randomforestsrc.org//reference/partial.rfsrc.html),
[`get.partial.plot.data`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)

## Examples

``` r
## ------------------------------------------------------------
##
## regression
##
## ------------------------------------------------------------

airq.obj <- randomForestSRC::rfsrc(Ozone ~ ., data = airquality, ntree = 100)

## partial effect for wind
prt_dta <- gg_partial_rfsrc(airq.obj,
                       xvar.names = c("Wind"))

# \donttest{
## with a pointwise 95% band from 25 subsample forests
set.seed(42)
prt_band <- gg_partial_rfsrc(airq.obj, xvar.names = "Wind",
                             band = TRUE, B = 25)
plot(prt_band)

# }
```
