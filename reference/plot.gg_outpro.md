# Plot varPro out-of-distribution scores

Renders a `gg_outpro` object as a ranked elbow (cases sorted from most
to least like the training data), a density of the scores, or both
side-by-side. The score is `percentile` when the object was built with a
`null` reference, and `distance` otherwise.

## Usage

``` r
# S3 method for class 'gg_outpro'
plot(x, panel = c("both", "elbow", "density"), threshold = NULL, ...)
```

## Arguments

- x:

  A `gg_outpro` object from
  [`gg_outpro`](https://ehrlinger.github.io/ggRandomForests/reference/gg_outpro.md).

- panel:

  One of `"both"` (default: a `patchwork` of elbow + density),
  `"elbow"`, or `"density"` (each returns a single `ggplot`).

- threshold:

  Numeric, or `NULL` (default). If set, draws a dashed reference line at
  that value on the plotted scale: in `[0, 1]` when percentiles are
  drawn, zero or more when distances are.

- ...:

  Currently unused.

## Value

A `ggplot` (single panel) or a `patchwork` (`panel = "both"`).

## Reading the distance

On the distance scale, look for where the elbow bends. A curve that runs
flat and then climbs steeply at the right has a few cases a long way
from the training data. The density shows the same thing as a long right
tail.

## Reading the percentile

On the percentile scale there is a known picture to compare against.
When the scored cases look like the reference, their percentiles spread
evenly over 0 to 1, so the elbow is close to a straight diagonal and the
density is roughly flat. When they do not, the scores pile up near 1.
For training cases scored against their own reference the diagonal is
guaranteed, so plot those without `null`.

## Comparing cohorts

Give each
[`gg_outpro`](https://ehrlinger.github.io/ggRandomForests/reference/gg_outpro.md)
result a `method` label column, bind them, and both panels color by it:


    a$method <- "train"
    b$method <- "new"
    plot(rbind(a, b))

Add the column with `$`, as here.
[`cbind()`](https://rdrr.io/r/base/cbind.html) returns a plain
`data.frame`, and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) then misses
this method.

Percentiles are drawn only when every scored case has one. Raw distances
are comparable only between calls that used the same fit and settings.

## See also

[`gg_outpro`](https://ehrlinger.github.io/ggRandomForests/reference/gg_outpro.md),
[`plot.gg_isopro`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_isopro.md)

## Examples

``` r
set.seed(42)
vp <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 50)
gg <- gg_outpro(varPro::outpro(vp))
plot(gg)

plot(gg, panel = "elbow", threshold = 0.3)
```
