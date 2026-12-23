# Tidy data from varPro out-of-distribution scores

Pulls the per-case distances out of a
[`outpro`](https://www.randomforestsrc.org/reference/outpro.html)
result, and, when you also hand it the matching
[`outpro.null`](https://www.randomforestsrc.org/reference/outpro.html)
reference, places each distance on a percentile scale.

## Usage

``` r
gg_outpro(object, ..., null = NULL)
```

## Arguments

- object:

  The list returned by
  [`outpro`](https://www.randomforestsrc.org/reference/outpro.html).
  `gg_outpro()` reads the scores in it and computes no distances itself;
  to score new cases, pass `newdata` to `outpro`.

- ...:

  Currently unused. Present before `null` so that `null` is only matched
  by name.

- null:

  Optional. The list returned by
  [`outpro.null`](https://www.randomforestsrc.org/reference/outpro.html)
  from the same fit and settings.

## Value

A `data.frame` of class `c("gg_outpro", "data.frame")`, one row per
scored case, in the order they were scored. Columns:

- obs:

  Integer; case index `1..n`.

- distance:

  Numeric; distance from the training data. Higher means less like the
  training data.

- percentile:

  Numeric in `[0, 1]`; the share of reference distances no larger than
  this one. `NA` when `null` is not given.

A `provenance` attribute records `source` (`"varPro::outpro"`), the
number of cases `n`, `prediction` (`TRUE` when `newdata` was scored),
the `distancef` method, the selected `variables`, whether a reference
was given (`has_null`) and its size (`n_null`, `NA` without one).

## What outpro is doing

A forest will give a prediction for any case you drop down it, including
one that looks nothing like the data it was grown on. It gives no
warning when it does.
[`outpro`](https://www.randomforestsrc.org/reference/outpro.html) asks
how far a case sits from the training data: by default it finds the
case's nearest training neighbors and averages the distances to them,
with each predictor standardized and weighted by its varPro importance.
A small distance means the forest has seen cases like this one. A large
distance means it is reaching.

A distance has no natural units, so on its own it only ranks.
[`outpro.null`](https://www.randomforestsrc.org/reference/outpro.html)
supplies the ruler: it scores a reference sample and keeps the empirical
distribution of those distances. A `percentile` of 0.99 says that 99
percent of the reference distances are no larger than this one.

To use the training cases as the reference, leave `nulldata` out. Then
no case counts as its own neighbor. If you pass the training data as
`nulldata`, each case matches itself at distance zero, the reference
distances shrink, and the percentiles of new cases come out too high.
Keep `nulldata` for typical cases the forest was not trained on.

## Which variables the distance looks at

The variables come from the `varpro` fit. With the default
`reduce = TRUE`, `outpro` uses only the variables that were selected as
important for the outcome, weighted by that importance (when fewer than
two pass its cutoff, it falls back to every variable in the importance
table). varPro squares the importance to get the weight, so in the
default distance a variable with half the importance counts a quarter as
much. A case can be very unusual on a variable the outcome does not
depend on and still get a small distance. To measure the distance on
every variable in the forest, or on a set you name, set `reduce` in the
`outpro` call. The variables used are in the `provenance` attribute, and
[`summary()`](https://rdrr.io/r/base/summary.html) prints them.

`outpro` takes a `varpro` fit or an `rfsrc` forest. It refuses a
[`uvarpro`](https://www.randomforestsrc.org/reference/uvarpro.html) fit.

## What you use this for

This is screening for cases unlike the training data. Use it to check
whether a new cohort sits inside the data a forest was trained on, or to
list the cases whose predictions deserve a second look. The score is not
a probability, and it is not a prediction of the outcome: a case at the
99th percentile is unusual, not "99% likely" to be anything.

For scores that do not involve an outcome at all, see
[`gg_isopro`](https://ehrlinger.github.io/ggRandomForests/reference/gg_isopro.md).

## Matching the reference to the scores

The percentile means something only when the scores and the reference
were computed the same way, so make both calls from the same fit with
the same `reduce`, `cutoff`, `neighbor` and `distancef`. `gg_outpro()`
compares the variables, weights, training means and standard deviations,
neighbor count and distance method, and stops when they differ. For the
forest-based distances (every `distancef` but the default `"knn"`) there
are differences it cannot see: `max.tree`, `max.rules.tree`, and a
different forest with the same variables and weights. With
`distancef = "kernel"` the scale is estimated separately in each call,
so distances from two calls are not strictly comparable.

The same settings are not always enough. With `reduce = TRUE`, varPro
recomputes the variable weights in each call, from a random sample of at
most 150 trees and at most 150 rules per tree (the defaults of the
`varpro` fit). With more trees than that, or larger trees, two calls get
different weights, and sometimes different variables, and `gg_outpro()`
stops. Call [`set.seed()`](https://rdrr.io/r/base/Random.html) with the
same value right before `outpro` and again right before `outpro.null`,
as in the example. Raising `max.tree` in those two calls does not help:
it is not used for the weights.

Training cases scored against their own reference have evenly spread
percentiles by construction. For those, look at `distance`.

## References

Ishwaran H, Kogalur U (2026). *varPro: Model-Independent Variable
Selection via the Rule-Based Variable Priority*. R package.
<https://CRAN.R-project.org/package=varPro>

## See also

[`plot.gg_outpro`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_outpro.md),
[`gg_isopro`](https://ehrlinger.github.io/ggRandomForests/reference/gg_isopro.md),
[`outpro`](https://www.randomforestsrc.org/reference/outpro.html)

## Examples

``` r
set.seed(42)
train <- mtcars[1:24, ]
test  <- mtcars[25:32, ]
vp <- varPro::varpro(mpg ~ ., data = train, ntree = 50)

# Score the held-out cars, with the training cars as the reference.
# The same seed before each call gives both the same variable weights.
set.seed(1)
op <- varPro::outpro(vp, newdata = test)
set.seed(1)
ref <- varPro::outpro.null(vp)
gg <- gg_outpro(op, null = ref)
gg
#> <gg_outpro>  from varPro::outpro  |  n: 8  |  reference n: 24
summary(gg)
#> <gg_outpro>  from varPro::outpro  |  n: 8
#>   rows: 8
#>   variables: wt, hp, disp, cyl, drat, vs
#>   distance quantiles (5%/50%/95%): 0.08996 / 0.1469 / 0.2159
#>   cases above the 95th reference percentile: 0 of 8
plot(gg, threshold = 0.95)
```
