# Plot a [`gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md) object, extracted variable importance of a [`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html) object

Draws a horizontal bar chart of the VIMP scores extracted by
[`gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md).
Each bar represents one predictor; bar length is proportional to its
VIMP: for permutation VIMP, the average rise in OOB prediction error
when that predictor's OOB values are randomly shuffled (an `rfsrc` fit
grown with `importance = TRUE` stores anti-split VIMP instead; see
[`gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)).
Predictors are sorted in descending order of importance so the most
influential variables appear at the top.

## Usage

``` r
# S3 method for class 'gg_vimp'
plot(x, relative = FALSE, lbls, labels = NULL, ...)
```

## Arguments

- x:

  [`gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)
  object created from a
  [`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html)
  object

- relative:

  If `TRUE`, plot relative VIMP: each variable's VIMP divided by the
  largest VIMP in its `set`, so the top variable reads 1 (for
  classification, the top variable within each class). A set with no
  positive VIMP is divided by its largest absolute VIMP instead, and an
  all-zero set stays at zero. Defaults to `FALSE`, raw VIMP.

- lbls:

  *Deprecated* as of v4.0.0; use `labels`. A named character vector of
  alternative variable labels.

- labels:

  Optional variable labels for the variable axis. One of: a named
  character vector (`c(bpd_last = "BP Diastole")`); a labelled data
  frame, whose `attr(col, "label")` values are read; or a two-column
  `key`/`label` data frame. Variables with no label keep their raw name.
  Defaults to `NULL` (raw names).

- ...:

  optional arguments passed to gg_vimp if necessary

## Value

`ggplot` object

## Details

Bars are colored by the `positive` flag: blue (`"steelblue"`) for
positive VIMP and red (`"firebrick"`) for VIMP at or below zero, which
flags predictors that *hurt* OOB accuracy when their signal is removed,
usually a sign of collinearity or a very noisy variable. In a
well-behaved forest most bars are positive; the legend is drawn only
when both signs are present. Add your own
[`scale_fill_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html)
(with `aesthetics = c("fill", "colour")`) to change the colors.

When `x` carries `lower` and `upper` columns, as
[`gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)
returns for a
[`subsample`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
result, each bar gets an error bar for its 95\\ the interval is scaled
with the bar.

## References

Breiman L. (2001). Random forests, Machine Learning, 45:5-32.

Ishwaran H. and Kogalur U.B. (2007). Random survival forests for R,
Rnews, 7(2):25-31.

Ishwaran H, Kogalur U (2026). Fast Unified Random Forests for Survival,
Regression, and Classification (RF-SRC). R package version 3.6.2.
<https://cran.r-project.org/package=randomForestSRC>

## See also

[`gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)

## Examples

``` r
## ------------------------------------------------------------
## classification example
## ------------------------------------------------------------
## -------- iris data
rfsrc_iris <- randomForestSRC::rfsrc(Species ~ ., data = iris, ntree = 50)
gg_dta <- gg_vimp(rfsrc_iris)
#> Warning: rfsrc object does not contain VIMP information. Computing permutation VIMP with vimp(importance = "permute")...
plot(gg_dta)


## ------------------------------------------------------------
## regression example
## ------------------------------------------------------------
## -------- air quality data
rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ ., airquality, ntree = 50)
gg_dta <- gg_vimp(rfsrc_airq)
#> Warning: rfsrc object does not contain VIMP information. Computing permutation VIMP with vimp(importance = "permute")...
plot(gg_dta)


```
