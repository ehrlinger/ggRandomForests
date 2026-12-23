# Summary methods for gg\_\* data objects

Where `print` gives you a one-line header, `summary` digs a level
deeper. Each `summary.gg_*()` method returns a `summary.gg` object: a
header line plus a few diagnostic statistics for that object type (the
OOB error curve, the top VIMP variables, a time range, the integrated
CRPS, and so on). `print.summary.gg()` renders it to the console.

## Usage

``` r
# S3 method for class 'gg_beta_uvarpro'
summary(object, ...)

# S3 method for class 'gg_sdependent'
summary(object, ...)

# S3 method for class 'summary.gg'
print(x, ...)

# S3 method for class 'gg_error'
summary(object, ...)

# S3 method for class 'gg_vimp'
summary(object, ...)

# S3 method for class 'gg_rfsrc'
summary(object, ...)

# S3 method for class 'gg_variable'
summary(object, ...)

# S3 method for class 'gg_partial'
summary(object, ...)

# S3 method for class 'gg_partial_rfsrc'
summary(object, ...)

# S3 method for class 'gg_partialpro'
summary(object, ...)

# S3 method for class 'gg_partial_varpro'
summary(object, ...)

# S3 method for class 'gg_roc'
summary(object, ...)

# S3 method for class 'gg_survival'
summary(object, ...)

# S3 method for class 'gg_varpro'
summary(object, ...)

# S3 method for class 'gg_udependent'
summary(object, ...)

# S3 method for class 'gg_brier'
summary(object, ...)

# S3 method for class 'gg_rhf'
summary(object, ...)

# S3 method for class 'gg_tune_rhf'
summary(object, ...)

# S3 method for class 'gg_learning'
summary(object, ...)

# S3 method for class 'gg_rhf_importance'
summary(object, ...)

# S3 method for class 'gg_isopro'
summary(object, ...)

# S3 method for class 'gg_outpro'
summary(object, ...)

# S3 method for class 'gg_beta_varpro'
summary(object, ...)

# S3 method for class 'gg_ivarpro'
summary(object, ...)

# S3 method for class 'gg_auct'
summary(object, ...)

# S3 method for class 'gg_shap'
summary(object, ...)

# S3 method for class 'gg_ale_rfsrc'
summary(object, ...)

# S3 method for class 'gg_ale_interaction'
summary(object, ...)
```

## Arguments

- object:

  A `gg_*` data object.

- ...:

  Not currently used.

- x:

  A `summary.gg` object (for `print.summary.gg`).

## Value

A `summary.gg` object: a list with `header` and `body` character
vectors. `print.summary.gg` returns it invisibly.

## See also

[`print.gg`](https://ehrlinger.github.io/ggRandomForests/reference/print.gg.md),
[`autoplot.gg`](https://ehrlinger.github.io/ggRandomForests/reference/autoplot.gg.md)

## Examples

``` r
set.seed(42)
airq <- na.omit(airquality)
rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50)
summary(gg_error(rf))
#> <gg_error>  from randomForestSRC  |  family: regr  |  ntree: 50  |  n: 111
#>   ntree: 50
#>   final OOB error: error=348.3
#>   min OOB error:   error=348.3
summary(gg_vimp(rf))
#> Warning: rfsrc object does not contain VIMP information. Computing permutation VIMP with vimp(importance = "permute")...
#> <gg_vimp>  from randomForestSRC  |  family: regr  |  ntree: 50  |  n: 111
#>   variables: 5
#>   positive VIMP: 5 / negative: 0
#>   top 5: Temp (386.4), Wind (235.1), Solar.R (48.43), Month (42.98), Day (18.22)
```
