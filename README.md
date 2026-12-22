
# ggRandomForests: Visually Exploring Random Forests

<!-- badges: start -->
[![cranlogs](https://cranlogs.r-pkg.org:443/badges/ggRandomForests)](https://cranlogs.r-pkg.org:443/badges/ggRandomForests)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/ggRandomForests)](https://cran.r-project.org/package=ggRandomForests)
[![R package version](https://img.shields.io/github/r-package/v/ehrlinger/ggRandomForests)](https://github.com/ehrlinger/ggRandomForests)

[![active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/badges/latest/active.svg)

[![R-CMD-check](https://github.com/ehrlinger/ggRandomForests/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ehrlinger/ggRandomForests/actions/workflows/R-CMD-check.yaml)
[![lint](https://github.com/ehrlinger/ggRandomForests/actions/workflows/lint.yaml/badge.svg)](https://github.com/ehrlinger/ggRandomForests/actions/workflows/lint.yaml)
[![pkgdown](https://github.com/ehrlinger/ggRandomForests/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/ehrlinger/ggRandomForests/actions/workflows/pkgdown.yaml)
[![Codecov test coverage](https://codecov.io/gh/ehrlinger/ggRandomForests/graph/badge.svg)](https://app.codecov.io/gh/ehrlinger/ggRandomForests)

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.11526.svg)](https://doi.org/10.5281/zenodo.11526)
<!-- badges: end -->

<img src="man/figures/README-overview.png" alt="ggRandomForests overview: predicted survival, variable importance, OOB error, and partial dependence" width="100%" />

`ggRandomForests` provides `ggplot2`-based diagnostic and exploration plots for random forests. It reads
`rfsrc` fits from [randomForestSRC::rfsrc()](https://cran.r-project.org/package=randomForestSRC), `varpro`
fits from [varPro::varpro()](https://cran.r-project.org/package=varPro), and `rhf` fits from
[randomForestRHF::rhf()](https://cran.r-project.org/package=randomForestRHF), a random-hazard forest for
time-to-event data whose predictor values can change during follow-up. It also supports `randomForest`
fits. Supported minimum versions are randomForestSRC 3.4.0, varPro 3.3.0, and randomForestRHF 2.0.3.
The package keeps the data step apart from the figure step, so you can inspect, save, or reuse the tidy
object on its own.

Listed in the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/).

## Installation

```r
# CRAN (stable)
install.packages("ggRandomForests")

# Development version from GitHub
# install.packages("remotes")
remotes::install_github("ehrlinger/ggRandomForests")
```

## Quick start

```r
library(randomForestSRC)
library(ggRandomForests)

# 1. Fit a forest (regression)
rf <- rfsrc(medv ~ ., data = MASS::Boston, importance = "permute")

# 2. Check convergence: did the forest grow enough trees?
plot(gg_error(rf))

# 3. Rank predictors by importance
plot(gg_vimp(rf))

# 4. Marginal dependence for top variables
gg_v <- gg_variable(rf)
plot(gg_v, xvar = "lstat")
plot(gg_v, xvar = rf$xvar.names, panel = TRUE, se = FALSE)

# 5. Partial dependence for a single predictor
pv <- plot.variable(rf, xvar.names = "lstat", partial = TRUE, show.plots = FALSE)
pd <- gg_partial(pv)
plot(pd)
```

For survival forests, see the package vignette:
```r
vignette("ggRandomForests")
```

For Random Hazard Forests with predictors that change during follow-up, see
the RHF article on the package website:
<https://ehrlinger.github.io/ggRandomForests/articles/rhf.html>

For variable importance with varPro (partial dependence, importance
z-scores, beta importance, individual/local importance, and isolation
forests), see the dedicated vignette:
```r
vignette("varpro", package = "ggRandomForests")
```

The unsupervised varPro tools, `gg_udependent()`, `gg_beta_uvarpro()`, and
`gg_sdependent()`, read structure off a `varPro::uvarpro()` fit with no outcome. They
have their own short article on the package website:
<https://ehrlinger.github.io/ggRandomForests/articles/uvarpro.html>

## Function reference

Grouped by what you are trying to look at. The first column is the function you
call, the second is what you hand it.

### The forest itself

| Function | Input | What you get |
|---|---|---|
| `gg_error()` | `rfsrc` / `randomForest` | OOB error vs. number of trees |
| `gg_vimp()` | `rfsrc` / `randomForest` | Variable importance ranking |
| `gg_rfsrc()` | `rfsrc` / `randomForest` | Predicted vs. observed values |
| `gg_variable()` | `rfsrc` / `randomForest` | Marginal dependence data frame |

### Partial dependence

| Function | Input | What you get |
|---|---|---|
| `gg_partial()` | `plot.variable` output | Partial dependence (continuous + categorical) |
| `gg_partial_rfsrc()` | `rfsrc` model | Partial dependence via `partial.rfsrc` |
| `surv_partial.rfsrc()` | `rfsrc` survival forest | Survival partial dependence, one or more predictors |
| `quantile_pts()` | numeric vector | Quantile cut points for coplot panels |

### Survival

| Function | Input | What you get |
|---|---|---|
| `gg_survival()` | `rfsrc` survival forest, or a data frame | Kaplan–Meier / Nelson–Aalen estimates |
| `gg_brier()` | `rfsrc` (survival) | Time-resolved Brier score and CRPS |
| `kaplan()` | data frame + interval/censor columns | Nonparametric Kaplan–Meier estimate |
| `nelson()` | data frame + interval/censor columns | Nonparametric Nelson–Aalen estimate |

### Classification and ROC

| Function | Input | What you get |
|---|---|---|
| `gg_roc()` | `rfsrc` / `randomForest` (class) | ROC curve data |
| `calc_roc()` | `rfsrc` / `randomForest` (class) | The sensitivity/specificity sweep behind `gg_roc()` |
| `calc_auc()` | `gg_roc` object | Area under the curve |

### Random Hazard Forests

For time-to-event data with predictors that change during follow-up, these read
an `rhf` fit or a saved tree-size tuning object. A hazard is the event-risk rate
at a particular time.

| Function | Input | What you get |
|---|---|---|
| `gg_rhf()` | `rhf` fit | Case-specific hazard or cumulative-hazard curves |
| `gg_auct()` | `rhf` fit | Time-varying AUC curve for event-risk discrimination |
| `gg_rhf_importance()` | `rhf` fit | Variable-priority matrix across time windows |
| `gg_tune_rhf()` | `tune.treesize.rhf` object | Inspected tree-size tuning path |

### varPro (variable priority)

These read a `varpro` fit rather than a forest. `varPro::varpro()` is the
supervised fit; `varPro::uvarpro()` is the unsupervised one, which needs no outcome.

| Function | Input | What you get |
|---|---|---|
| `gg_varpro()` | `varpro` fit | Release-rule variable importance |
| `gg_beta_varpro()` | `varpro` fit | Per-variable lasso-beta importance |
| `gg_ivarpro()` | `varpro` fit | Individual (local) variable importance |
| `gg_partial_varpro()` | `varpro` fit | Partial dependence (alias: `gg_partialpro()`) |
| `gg_isopro()` | `isopro` fit | Isolation-forest anomaly scores |
| `gg_outpro()` | `outpro()` result | Out-of-distribution scores: how far a case sits from the training data |
| `gg_udependent()` | `uvarpro` fit | Variable dependency graph |
| `gg_beta_uvarpro()` | `uvarpro` fit | Per-variable lasso-beta importance |
| `gg_sdependent()` | `uvarpro` fit | Signal-variable detection |
| `varpro_feature_names()` | character vector | Original names behind one-hot encoded features |
| `varpro_coverage()` | `varpro` fit | Share of trees that tested each variable, next to its z |

### SHAP

| Function | Input | What you get |
|---|---|---|
| `gg_shap()` | `rfsrc` / `randomForest` | Shapley additive explanation values |
| `shap_importance()` | `gg_shap` object | Global importance bar chart |
| `shap_beeswarm()` | `gg_shap` object | Beeswarm summary plot |
| `shap_dependence()` | `gg_shap` object | Dependence plot for one predictor |

Each `gg_*` function has a matching `plot()` S3 method that hands back a single plottable object: a `ggplot`
you extend with `+`, or a `patchwork` composite for the multi-panel methods. Every `gg_*` object also has `print()` and `summary()` methods: `print()`
shows a short header at the REPL rather than dumping every row (use `head()` when you want the rows), and
`summary()` gives you a diagnostics object you can print or keep.

## Why ggRandomForests?

The package is built on one decision: keep the data step and the figure step apart. The `gg_*`
functions pull a tidy data object out of the forest; the `plot()` methods turn that object into a
`ggplot2` figure. Two things follow from that split.

First, the data object stands on its own. It carries everything its plot needs, so you can save it,
inspect it, or come back to it later without keeping the original forest (which can be large)
in memory.

Second, you are never locked into the default figure. Because a `plot()` method returns a single
plottable object (a `ggplot`, or a `patchwork` composite for the multi-panel methods), you can add
layers, swap scales, or apply a theme; and if the default is not what you want, you can ignore it
entirely and build the figure from the tidy data yourself.

## Recent changes

See [NEWS.md](NEWS.md) for the full changelog. Recent highlights:

- **v4.1.0** `gg_partial_rfsrc(band = TRUE)` adds a pointwise, nominal 95% band from subsample refits; partial dependence grids now stop at the 5th and 95th percentiles (`trim = 0.05`; `trim = 0` restores the full range), and `plot()` draws a rug of the training values. New `gg_learning()` and `learning_subsample()` draw learning curves for OOB error and VIMP-ranking stability against the number of events. `gg_vimp()` records the VIMP method an `rfsrc` fit used, since `importance = TRUE` there means anti-split, not permutation, VIMP.
- **v4.0.0** Random Hazard Forests: `gg_rhf()` for case-specific event-risk curves, `gg_auct()` for time-varying discrimination, `gg_rhf_importance()` for variable priority across time windows, and `gg_tune_rhf()` for inspecting a saved tree-size tuning path.
- **v3.5.1** `gg_roc()` on an `rfsrc` forest now honors the documented `which_outcome = 0`, which had been returning an unusable two-row object; `gg_partial_rfsrc()` rejects a non-forest with a real error instead of "argument is of length zero". Also a test-only fix for the `gcc-UBSAN` report filed against 3.5.0.
- **v3.5.0** varPro fixes: `plot.gg_varpro()` no longer draws a phantom "NA" category, `gg_partial_varpro()` warns when you name a variable the fit cannot reach, and `scale = "chf"` now honors `xvar.names` instead of computing every variable. Vignette figures render with `ragg`, which cut the source tarball from 4.7 MB to 2.3 MB.
- **v3.4.0** Unsupervised varPro wrappers (`gg_beta_uvarpro()`, `gg_sdependent()`) with their own vignette; `gg_partial_rfsrc()` now handles factor predictors correctly.
- **v3.3.0** varPro partial plots default to interpretable scales: probability for classification, survival S(&tau;) for survival.
- **v3.1.0** varPro integration: release-rule importance, partial dependence, local importance, anomaly scores, and the dependency graph.

## References

Breiman, L. (2001). Random forests, *Machine Learning*, 45:5–32.

Ishwaran H. and Kogalur U.B. (2026). *Fast Unified Random Forests for Survival,
Regression, and Classification (RF-SRC).* R package version 3.6.2.
<https://cran.r-project.org/package=randomForestSRC>

Ishwaran H. and Kogalur U.B. (2007). Random survival forests for R. *R News* 7(2), 25–31.

Ishwaran H., Kogalur U.B., Blackstone E.H. and Lauer M.S. (2008). Random survival forests.
*Ann. Appl. Statist.* 2(3), 841–860.

Lu M. and Ishwaran H. (2024). Model-independent variable selection via the
rule-based variable priority framework. *arXiv preprint* arXiv:2409.09003.
<https://arxiv.org/abs/2409.09003>

Ishwaran H. and Kogalur U.B. (2026). *Model-Independent Variable Selection via
the Rule-Based Variable Priority.* R package version 3.2.0.
<https://cran.r-project.org/package=varPro>

Ishwaran H., Hsich E.M., Kogalur U.B. and Lee D.K.K. (2026). Random Hazard
Forests. *arXiv preprint* arXiv:2608.21597.
<https://doi.org/10.48550/arXiv.2608.21597>

Ishwaran H. and Kogalur U.B. (2026). *randomForestRHF: Random Hazard Forests.*
R package version 2.0.0. <https://cran.r-project.org/package=randomForestRHF>

Liaw A. and Wiener M. (2002). Classification and Regression by randomForest. *R News* 2(3), 18–22.

Wickham H. (2009). *ggplot2: Elegant Graphics for Data Analysis*. Springer New York.
