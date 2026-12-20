# Plot a [`gg_error`](https://ehrlinger.github.io/ggRandomForests/reference/gg_error.md) object

A plot of the cumulative OOB error rates of the random forest as a
function of number of trees.

## Usage

``` r
# S3 method for class 'gg_error'
plot(x, min_trees = 1, ...)
```

## Arguments

- x:

  A
  [`gg_error`](https://ehrlinger.github.io/ggRandomForests/reference/gg_error.md)
  object created from either a
  [`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html) or a
  [`randomForest`](https://rdrr.io/pkg/randomForest/man/randomForest.html)
  object. A raw forest object may also be supplied and will be passed
  through
  [`gg_error`](https://ehrlinger.github.io/ggRandomForests/reference/gg_error.md)
  automatically before plotting.

- min_trees:

  Draw the curve from this number of trees on. The error of the first
  few trees rests on few out-of-bag cases and swings widely, and that
  swing sets the y-axis; starting at, say, 25 trees shows the
  convergence that matters. Defaults to `1`, the whole curve.

- ...:

  Extra arguments forwarded to the underlying `ggplot2` geometry calls
  (e.g. `size`, `linetype`).

## Value

A `ggplot` object with `ntree` on the x-axis and OOB error rate on the
y-axis. Single-outcome forests (regression, survival) produce a single
line; multi-outcome forests (classification) produce one colored line
per class.

## Details

The gg_error plot tracks the convergence of the randomForest. It
reproduces the error plot from the
[`plot.rfsrc`](https://www.randomforestsrc.org//reference/plot.rfsrc.html)
function.

## References

Breiman L. (2001). Random forests, Machine Learning, 45:5-32.

Ishwaran H. and Kogalur U.B. (2007). Random survival forests for R,
Rnews, 7(2):25-31.

Ishwaran H, Kogalur U (2026). Fast Unified Random Forests for Survival,
Regression, and Classification (RF-SRC). R package version 3.6.2.
<https://cran.r-project.org/package=randomForestSRC>

## See also

[`gg_error`](https://ehrlinger.github.io/ggRandomForests/reference/gg_error.md)
[`rfsrc`](https://www.randomforestsrc.org//reference/rfsrc.html)
[`plot.rfsrc`](https://www.randomforestsrc.org//reference/plot.rfsrc.html)

## Examples

``` r
## Examples from RFSRC package...
## ------------------------------------------------------------
## classification example
## ------------------------------------------------------------
## ------------- iris data
## You can build a randomForest
rfsrc_iris <- randomForestSRC::rfsrc(Species ~ ., data = iris,
  ntree = 100,
  forest = TRUE,
  importance = TRUE,
  tree.err = TRUE,
  block.size = 1,
  save.memory = TRUE)

# Get a data.frame containing error rates
gg_dta <- gg_error(rfsrc_iris)

# Plot the gg_error object
plot(gg_dta)

# Start the curve at 25 trees, past the noisy first few
plot(gg_dta, min_trees = 25)


## RandomForest example
rf_iris <- randomForest::randomForest(Species ~ .,
  data = iris,
  forest = TRUE,
  importance = TRUE,
  tree.err = TRUE,
  save.memory = TRUE
)
gg_dta <- gg_error(rf_iris)
plot(gg_dta)


gg_dta <- gg_error(rf_iris, training = TRUE)
plot(gg_dta)

## ------------------------------------------------------------
## Regression example
## ------------------------------------------------------------
## ------------- airq data
rfsrc_airq <- randomForestSRC::rfsrc(Ozone ~ .,
  data = airquality,
  ntree = 100,
  na.action = "na.impute",
  forest = TRUE,
  importance = TRUE,
  tree.err = TRUE,
  save.memory = TRUE
)

# Get a data.frame containing error rates
gg_dta <- gg_error(rfsrc_airq)

# Plot the gg_error object
plot(gg_dta)



## ------------- Boston data
if (requireNamespace("MASS", quietly = TRUE)) {
  data(Boston, package = "MASS")
  Boston$chas <- as.logical(Boston$chas)
  rfsrc_boston <- randomForestSRC::rfsrc(medv ~ .,
    data = Boston,
    ntree = 100,
    forest = TRUE,
    importance = TRUE,
    tree.err = TRUE,
    save.memory = TRUE
  )

  # Get a data.frame containing error rates
  gg_dta <- gg_error(rfsrc_boston)

  # Plot the gg_error object
  plot(gg_dta)
}


## ------------- mtcars data
rfsrc_mtcars <- randomForestSRC::rfsrc(mpg ~ ., data = mtcars,
  ntree = 100,
  importance = TRUE,
  save.memory = TRUE,
  forest = TRUE,
  tree.err = TRUE)

# Get a data.frame containing error rates
gg_dta<- gg_error(rfsrc_mtcars)

# Plot the gg_error object
plot(gg_dta)



## ------------------------------------------------------------
## Survival example
## ------------------------------------------------------------
## ------------- veteran data
## randomized trial of two treatment regimens for lung cancer
data(veteran, package = "randomForestSRC")
rfsrc_veteran <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
                       ntree = 100, tree.err = TRUE)

gg_dta <- gg_error(rfsrc_veteran)
plot(gg_dta)


## ------------- pbc data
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

#========
# build the forest:
rfsrc_pbc <- randomForestSRC::rfsrc(
  Surv(years, status) ~ .,
 dta_train,
 ntree = 100,
 nsplit = 10,
 na.action = "na.impute",
 tree.err = TRUE,
 forest = TRUE,
 importance = TRUE,
 save.memory = TRUE
)


gg_dta <- gg_error(rfsrc_pbc)
plot(gg_dta)

```
