# Variable Importance (VIMP) data object

`gg_vimp` extracts the variable importance (VIMP) information from a
[`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html) or
[`randomForest`](https://rdrr.io/pkg/randomForest/man/randomForest.html)
object and reshapes it into a tidy data set.

## Usage

``` r
gg_vimp(object, nvar, ...)
```

## Arguments

- object:

  A [`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html)
  object, the output from
  [`vimp`](https://www.randomforestsrc.org//reference/vimp.rfsrc.html)
  or
  [`subsample`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html),
  or a fitted
  [`randomForest`](https://rdrr.io/pkg/randomForest/man/randomForest.html).

- nvar:

  Number of variables to include in the output.

- ...:

  arguments passed to the
  [`vimp.rfsrc`](https://www.randomforestsrc.org//reference/vimp.rfsrc.html)
  function if the
  [`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html)
  object does not contain importance information.

## Value

`gg_vimp` object. A `data.frame` of VIMP measures in rank order, with
columns `vars`, `set` (the importance measure), `vimp` and `positive`. A
classification forest with class-wise permutation importance has one set
per class plus the overall measure; a `randomForest` classification fit
grown with `importance = FALSE` stores only node impurity, so it has a
single set. When `randomForest` objects lack stored importance values a
warning is issued and `NA` placeholders (columns `vimp`, `vars` and
`positive`) are returned so plots remain reproducible. For an `rfsrc`
fit, the `vimp_type` attribute names the VIMP method (for example
`"anti"` or `"permute"`). It is `NULL` for a `randomForest` fit and for
an `rfsrc` fit grown with `forest = FALSE` (the method is read from
`object$forest$importance`).

For a
[`subsample`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
result the frame also has columns `se`, `lower` and `upper`: the
delete-d jackknife standard error of each VIMP (Ishwaran and Lu, 2019),
from `extract.subsample(object, standardize = FALSE)$se.jk.Z`, and the
VIMP plus or minus `qnorm(0.975)` of them, a nominal 95\\ interval. The
VIMP itself is the full forest's, unchanged. `randomForestSRC` gives the
standard error for the overall measure only, so a classification
forest's class-wise sets carry `NA` there, as does the single class a
`which.outcome` call selects.
[`plot.gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_vimp.md)
draws the interval as an error bar.

## Details

`gg_vimp()` reports whatever importance the forest stored; it computes
nothing itself, except for an `rfsrc` fit that stored no importance (see
below). The importance this documentation describes is **permutation
(Breiman-Cutler) variable importance**: the forest permutes a variable's
observed values across the out-of-bag (OOB) cases, runs those perturbed
cases down the already-grown trees, and measures how much the OOB
prediction error climbs. That perturbation is synthetic (the variable's
link to the response is broken on purpose) so a large increase means the
variable was carrying genuine signal; near-zero or negative values mean
it added noise or nothing at all.

**A `randomForest` fit needs `importance = TRUE` to give you this.**
[`randomForest::randomForest()`](https://rdrr.io/pkg/randomForest/man/randomForest.html)
defaults to `importance = FALSE`, and that fit stores only a
node-impurity measure (`IncNodePurity`, RSS, for regression;
`MeanDecreaseGini` for classification), which is not a permutation
quantity and is not comparable to one. It is the only importance the
forest kept, so it is what `gg_vimp()` reports, in the `vimp` column,
same as any other. Nothing marks the difference in the plot. So
`gg_vimp(randomForest(y ~ ., data))` ranks by node purity; pass
`importance = TRUE` and you get permutation VIMP (`%IncMSE` for
regression), and `colnames(object$importance)` tells you which one you
have.
[`randomForestSRC::rfsrc()`](https://www.randomforestsrc.org//reference/rfsrc.html)
has a trap of its own: since randomForestSRC 2.14.0, `importance = TRUE`
means `"anti"` (anti-split) VIMP, which assigns each OOB case to the
opposite daughter node rather than permuting. It is faster but not the
same quantity. Ask for `importance = "permute"` to get permutation VIMP.
For an `rfsrc` fit, the `vimp_type` attribute of the result records the
method the forest used (`"anti"`, `"permute"`, ...), so
`attr(gg_vimp(fit), "vimp_type")` tells you which one you have. The
method is read from `object$forest$importance`, so the attribute is
`NULL` for a `randomForest` fit and for an `rfsrc` fit grown with
`forest = FALSE`. When an `rfsrc` fit stored no importance at all,
`gg_vimp()` warns and computes it with
`randomForestSRC::vimp(importance = "permute")`.

When a `randomForest` fit carries both measures, `gg_vimp()` reports the
permutation one and leaves node purity out of the ranking; the two run
on different scales and mean different things, so putting them in one
ordering would be meaningless. Read `randomForest::importance(object)`
if you want both. A classification fit names that pair
`MeanDecreaseAccuracy` and `MeanDecreaseGini`, and stores a permutation
column per class besides. Those per-class columns are all permutation
measures on one scale, so `gg_vimp()` keeps them together, names each in
the `set` column, and drops only the Gini one.

[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)
takes the opposite route, comparing local estimators on real observed
data through varPro's release rules, with no permutation and no
synthetic features. The two approaches answer "which variables matter?"
by opposite mechanisms, so a variable can rank differently under each,
and that disagreement is itself informative: it often signals
interaction structure or non-monotone effects that one mechanism
surfaces and the other obscures.

For survival forests, VIMP is measured against the ensemble cumulative
hazard function (CHF); the error metric is one minus the concordance
index (C-statistic). Variables with non-positive VIMP are flagged in the
`positive` column and colored differently by
[`plot.gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_vimp.md).

## References

Ishwaran H. (2007). Variable importance in binary regression trees and
forests, *Electronic J. Statist.*, 1:519-537.

Ishwaran H. and Lu M. (2019). Standard errors and confidence intervals
for variable importance in random forest regression, classification, and
survival. *Statistics in Medicine*, 38:558-582.

## See also

[`plot.gg_vimp`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_vimp.md)
[`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html)

[`vimp`](https://www.randomforestsrc.org//reference/vimp.rfsrc.html)
[`gg_varpro`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)

## Examples

``` r
## ------------------------------------------------------------
## classification example
## ------------------------------------------------------------
## -------- iris data
rfsrc_iris <- randomForestSRC::rfsrc(Species ~ .,
  data = iris,
  ntree = 50,
  importance = "permute"
)
gg_dta <- gg_vimp(rfsrc_iris)
plot(gg_dta)


## ------------------------------------------------------------
## regression example
## ------------------------------------------------------------

## -------- air quality data
rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ ., airquality,
  ntree = 50,
  importance = "permute"
)
gg_dta <- gg_vimp(rfsrc_airq)
plot(gg_dta)



## -------- Boston data
if (requireNamespace("MASS", quietly = TRUE)) {
  data(Boston, package = "MASS")
  rfsrc_boston <- randomForestSRC::rfsrc(medv ~ ., Boston,
    ntree = 50,
    importance = "permute"
  )
  gg_dta <- gg_vimp(rfsrc_boston)
  plot(gg_dta)

  ## importance = TRUE for permutation VIMP; without it randomForest stores
  ## only IncNodePurity, which is what you would be ranking (see Details).
  rf_boston <- randomForest::randomForest(medv ~ ., Boston,
    importance = TRUE
  )
  gg_dta <- gg_vimp(rf_boston)
  plot(gg_dta)
}



## -------- mtcars data
rfsrc_mtcars <- randomForestSRC::rfsrc(mpg ~ .,
  data = mtcars,
  ntree = 50,
  importance = "permute"
)
gg_dta <- gg_vimp(rfsrc_mtcars)
plot(gg_dta)


## ------------------------------------------------------------
## survival example
## ------------------------------------------------------------

## -------- veteran data
data(veteran, package = "randomForestSRC")
rfsrc_veteran <- randomForestSRC::rfsrc(Surv(time, status) ~ .,
  data = veteran,
  ntree = 50,
  importance = "permute"
)

gg_dta <- gg_vimp(rfsrc_veteran)
plot(gg_dta)


## -------- pbc data
data(pbc, package = "randomForestSRC", envir = environment())
# Recode: binary columns to logical, low-cardinality columns to factors.
for (ind in seq_len(dim(pbc)[2])) {
  if (!is.factor(pbc[, ind])) {
    if (length(unique(pbc[which(!is.na(pbc[, ind])), ind])) <= 2) {
      if (sum(range(pbc[, ind], na.rm = TRUE) == c(0, 1)) == 2) {
        pbc[, ind] <- as.logical(pbc[, ind])
      }
    }
  } else {
    if (length(unique(pbc[which(!is.na(pbc[, ind])), ind])) <= 2) {
      if (sum(sort(unique(pbc[, ind])) == c(0, 1)) == 2) {
        pbc[, ind] <- as.logical(pbc[, ind])
      }
      if (sum(sort(unique(pbc[, ind])) == c(FALSE, TRUE)) == 2) {
        pbc[, ind] <- as.logical(pbc[, ind])
      }
    }
  }
  if (!is.logical(pbc[, ind]) &&
    length(unique(pbc[which(!is.na(pbc[, ind])), ind])) <= 5) {
    pbc[, ind] <- factor(pbc[, ind])
  }
}
# Convert age from days to years
pbc$age <- pbc$age / 364.24
pbc$years <- pbc$days / 364.24
pbc <- pbc[, -which(colnames(pbc) == "days")]
pbc$treatment <- as.numeric(pbc$treatment)
pbc$treatment[which(pbc$treatment == 1)] <- "DPCA"
pbc$treatment[which(pbc$treatment == 2)] <- "placebo"
pbc$treatment <- factor(pbc$treatment)
# Split into a training set (assigned treatment) and a test set (not assigned)
dta_train <- pbc[-which(is.na(pbc$treatment)), ]
pbc_test <- pbc[which(is.na(pbc$treatment)), ]

# ========
# build the forest:
rfsrc_pbc <- randomForestSRC::rfsrc(
  Surv(years, status) ~ .,
  dta_train,
  ntree = 50,
  nsplit = 10,
  na.action = "na.impute",
  forest = TRUE,
  importance = "permute",
  save.memory = TRUE
)

gg_dta <- gg_vimp(rfsrc_pbc)
plot(gg_dta)


# Restrict to only the top 10.
gg_dta <- gg_vimp(rfsrc_pbc, nvar = 10)
plot(gg_dta)


# \donttest{
## VIMP with 95% delete-d jackknife intervals from subsample()
rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ ., na.omit(airquality),
                                     ntree = 50, importance = TRUE)
smp_airq <- randomForestSRC::subsample(rfsrc_airq, B = 25,
                                       verbose = FALSE)
plot(gg_vimp(smp_airq))

# }
```
