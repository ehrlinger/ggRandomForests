# `autoplot` methods for ggRandomForests data objects

These let you call
[`ggplot2::autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
on any `gg_*` object ggRandomForests returns. Each is a thin wrapper
around the matching `plot.gg_*()` S3 method, and `...` passes straight
through, so every argument those plot methods take is still available
here.

## Usage

``` r
# S3 method for class 'gg_error'
autoplot(object, ...)

# S3 method for class 'gg_vimp'
autoplot(object, ...)

# S3 method for class 'gg_rfsrc'
autoplot(object, ...)

# S3 method for class 'gg_variable'
autoplot(object, ...)

# S3 method for class 'gg_partial'
autoplot(object, ...)

# S3 method for class 'gg_partial_rfsrc'
autoplot(object, ...)

# S3 method for class 'gg_partialpro'
autoplot(object, ...)

# S3 method for class 'gg_partial_varpro'
autoplot(object, ...)

# S3 method for class 'gg_roc'
autoplot(object, ...)

# S3 method for class 'gg_survival'
autoplot(object, ...)

# S3 method for class 'gg_brier'
autoplot(object, ...)

# S3 method for class 'gg_rhf'
autoplot(object, ...)

# S3 method for class 'gg_tune_rhf'
autoplot(object, ...)

# S3 method for class 'gg_learning'
autoplot(object, ...)

# S3 method for class 'gg_auct'
autoplot(object, ...)

# S3 method for class 'gg_rhf_importance'
autoplot(object, ...)

# S3 method for class 'gg_varpro'
autoplot(object, ...)

# S3 method for class 'gg_udependent'
autoplot(object, ...)

# S3 method for class 'gg_isopro'
autoplot(object, ...)

# S3 method for class 'gg_outpro'
autoplot(object, ...)

# S3 method for class 'gg_shap'
autoplot(object, ...)

# S3 method for class 'gg_ale_rfsrc'
autoplot(object, ...)

# S3 method for class 'gg_ale_interaction'
autoplot(object, ...)
```

## Arguments

- object:

  A `gg_*` data object (see Details).

- ...:

  Additional arguments passed to the underlying `plot.gg_*()` method.

## Value

A `ggplot` object.

## Details

The following `gg_*` classes are supported:

- `gg_error`:

  OOB error vs. number of trees

- `gg_vimp`:

  Variable importance ranking

- `gg_rfsrc`:

  Predicted vs. observed values

- `gg_variable`:

  Marginal dependence

- `gg_partial`:

  Partial dependence (via `plot.variable`)

- `gg_partial_rfsrc`:

  Partial dependence (via `partial.rfsrc`)

- `gg_partial_varpro`:

  Partial dependence (via varPro)

- `gg_partialpro`:

  Partial dependence via varPro (deprecated alias)

- `gg_varpro`:

  Variable importance from varPro

- `gg_outpro`:

  Out-of-distribution scores from varPro

- `gg_roc`:

  ROC curve

- `gg_survival`:

  Survival / cumulative hazard curves

- `gg_brier`:

  Time-resolved Brier score and CRPS

- `gg_rhf`:

  Random Hazard Forest hazard curves

- `gg_tune_rhf`:

  Random Hazard Forest tuning path

- `gg_learning`:

  Learning curves for error and VIMP stability

- `gg_auct`:

  Random Hazard Forest time-varying AUC

- `gg_rhf_importance`:

  Random Hazard Forest variable priority

- `gg_shap`:

  SHAP explanations

## Examples

``` r
# \donttest{
library(ggplot2)
set.seed(42)
rf <- randomForestSRC::rfsrc(Ozone ~ ., data = na.omit(airquality),
                              ntree = 50, importance = TRUE,
                              tree.err = TRUE)
autoplot(gg_error(rf))

autoplot(gg_vimp(rf))

# }
```
