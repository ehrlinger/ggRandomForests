# Exploring variable importance with varPro

``` r

library(ggplot2)

# Match the pattern used by the regression/survival vignettes: try the
# installed package first, fall back to pkgload::load_all() for the
# R CMD check vignette rebuild where the package isn't yet on
# .libPaths(). All varPro calls below are ::-qualified, so no
# library(varPro) is needed.
if (requireNamespace("ggRandomForests", quietly = TRUE)) {
  library(ggRandomForests)
} else if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(export_all = FALSE, helpers = FALSE,
                    attach_testthat = FALSE)
} else {
  stop("Install ggRandomForests (or pkgload for dev builds) to render this vignette.")
}
```

## What varPro is

Random-forest variable importance has, for two decades, mostly meant
*permutation importance*: shuffle a column, measure the drop in OOB
accuracy, repeat. It works, but the score is computed against
artificially modified data that never appeared in the training set, and
when predictors are correlated the shuffled column is an implausible
counterfactual, not a neutral baseline. Knockoff-style methods clean up
some of that, but they introduce their own synthetic features and rely
on explicit distributional assumptions about the predictors.

varPro ([Lu and Ishwaran 2024](#ref-Lu2024varpro); [Ishwaran and Kogalur
2026](#ref-Ishwaran:varPro:software:2026)) takes a different path,
grounded entirely in *observed* data. Think of each decision tree as a
long chain of “if/then” clauses. varPro harvests those clauses as
*rules*, and for each rule it identifies a specific region of the
predictor space where a handful of variables jointly constrain the
response. To measure one variable’s contribution, it compares a *local
estimator* (the response summary restricted to that rule’s region)
against a “released” estimator where the constraint on the tested
variable has been lifted. That comparison, averaged over rules and
trees, is the variable’s importance z-score. Every observation used in
the contrast is real training data; nothing is permuted, nothing is
synthesised.

The “release” metaphor is the right one. Imagine holding a rope at
several points along its length (the rule constraints). Releasing your
grip at one point (while keeping the others in place) tells you how taut
that section was. Variables that go slack when released were carrying
load; variables that stay taut were redundant given the rest.

Operationally, varPro’s *guided splitting* steers tree growth so that
rules concentrate in informative regions, and the subsequent *rule
harvesting* step selects the rules that survived the importance
pre-filter. By default, variables below a noise threshold are dropped
before reporting (the importance z is pre-filtered), so the final
ranking contains only variables that earned a seat at the table (see the
[varPro tools
reference](https://www.varprotools.org/articles/getstarted.html) for
worked implementation details). Split-weights encode each variable’s
relative importance at each tree node, propagating that signal through
the release-rule contrasts and into the partial-dependence curves.

Cross-validation via `cv.varpro()` returns three views of the importance
ranking: `$imp` (the default, point-estimate ranking), `$imp.conserve`
(one-SD rule: only variables whose lower confidence bound is positive),
and `$imp.liberal` (any variable with a positive point estimate). The
conservative cut is the right default when you want to hand a short list
to a collaborator; the liberal cut is better for exploratory screening
when you’d rather miss nothing.

For classification, the importance decomposes into an `$unconditional`
score (averaged over all classes) and per-class `$conditional.z` scores.
When a variable separates *one* class from the others but is
uninformative overall, the unconditional z can be near zero while a
single conditional z is large; the conditional view catches that.
One-hot consolidation via `get.orgvimp()` and `get.topvars()` maps the
per-level scores back to the original factor, so downstream reporting
stays on familiar ground.

That core machinery feeds five supervised ggRandomForests wrappers.
**[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)**
summarizes the per-tree importance distribution.
**[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md)**
refines those release-rule contrasts with a per-rule lasso.
**[`gg_partial_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_varpro.md)**
turns the release machinery into partial-dependence curves.
**[`gg_isopro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_isopro.md)**
scores observations for anomaly using an isolation-forest variant.
**[`gg_ivarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ivarpro.md)**
computes per-observation local importance. A separate set of
*unsupervised* wrappers
([`gg_udependent()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_udependent.md),
[`gg_beta_uvarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_uvarpro.md),
and
[`gg_sdependent()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_sdependent.md))
reads structure off a `uvarpro()` fit that has no response at all; those
get their own walk-through in the companion [uvarpro
article](https://ehrlinger.github.io/ggRandomForests/articles/uvarpro.html)
on the package website.

This vignette walks the five supervised wrappers on three worked
examples: a regression problem (Boston housing), a classification
problem (iris, binary and multi-class), and a survival problem (PBC).
The closing section is a one-page reference matrix mapping each wrapper
to the forest families it supports.

## Regression: Boston housing

We start with the Boston housing data: 506 census tracts, 13 numeric
predictors, median home value as the response.

``` r

data("Boston", package = "MASS")
set.seed(20260527L)
# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
v_boston <- if (is.null(.vp$v_boston)) {
  varPro::varpro(medv ~ ., data = Boston, ntree = 50)
} else {
  .vp$v_boston
}
# A varpro fit is a large list; a bare `v_boston` would render every
# component, including the full per-rule `$results` table. Show its
# structure instead: one line per component.
str(v_boston, max.level = 1)
```

    List of 14
     $ rf              :List of 49
      ..- attr(*, "class")= chr [1:3] "rfsrc" "grow" "regr"
     $ split.weight    : NULL
     $ split.weight.raw: list()
     $ max.rules.tree  : num 150
     $ max.tree        : num 50
     $ results         :'data.frame':   6587 obs. of  5 variables:
     $ xvar.org.names  : chr [1:13] "crim" "zn" "indus" "chas" ...
     $ xvar.names      : chr [1:13] "crim" "zn" "indus" "chas" ...
     $ yvar.names      : chr "medv"
     $ x               :'data.frame':   506 obs. of  13 variables:
      ..- attr(*, "hotencode")= logi FALSE
      ..- attr(*, "xvar.names")= chr [1:13] "crim" "zn" "indus" "chas" ...
      ..- attr(*, "xvar.map")= Named chr [1:13] "crim" "zn" "indus" "chas" ...
      .. ..- attr(*, "names")= chr [1:13] "crim" "zn" "indus" "chas" ...
     $ y               : num [1:506] 24 21.6 34.7 33.4 36.2 28.7 22.9 27.1 16.5 18.9 ...
     $ y.org           : num [1:506] 24 21.6 34.7 33.4 36.2 28.7 22.9 27.1 16.5 18.9 ...
     $ family          : chr "regr"
     $ model.info      :List of 6
     - attr(*, "class")= chr "varpro"

> **Why 50 trees**
>
> CRAN rebuilds every vignette within a fixed compute budget, so the
> forests here are sized to it: each `varpro()` fit this vignette runs,
> or loads from its precomputed bundle, has 50 trees, well below
> varPro’s default of 500. We treat 500 trees as the bare minimum,
> enough only to check that the code runs; about 5,000 is typical in
> production, so do not copy the tree count here into an analysis.

`varpro()` builds the importance machinery (release rules, per-tree
scores, the splitweight vector) once. Every subsequent figure in this
section reads off that single fit. The formula interface is intentional:
varPro is model-independent in the sense that it doesn’t assume a linear
or parametric relationship between predictors and response, but it does
require you to name a response so the guided splitting has something to
optimize toward.

### Per-tree importance with `gg_varpro()`

The first question varPro answers is the same one permutation importance
answers: which variables matter, ranked.
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)
extracts the per-tree importance scores and draws their distribution as
a horizontal boxplot, one row per variable. Rows are sorted by the
median tree, but the highlight follows z, varPro’s winsorised mean
across the trees, against a configurable cutoff (default 0.79), so a
variable can be highlighted with its median left of the line, or the
reverse. Read the spread, not just the position: a tight box means every
tree agrees on that variable.

``` r

plot(gg_varpro(v_boston))
```

![](varpro_files/figure-html/boston-gg-varpro-1.png)

The narrow boxes near the top are the variables varPro is confident
about: every tree agrees they matter. Wide boxes that straddle the
cutoff line are the ones to look at twice; the forest disagrees with
itself. That disagreement isn’t noise to suppress: it can mean the
variable matters in some rule regions but not others, which is the kind
of structured heterogeneity that model-independent methods are built to
detect. Variables that fall entirely below the cutoff are still drawn
here, just not highlighted. That is the completeness fit at work: on
varPro’s defaults the weakest of them are screened out upstream, and the
plot never shows they were candidates at all.

An open box, usually a flat line at zero (here `chas` and `zn`), marks a
variable that got an importance score in fewer than 10% of the trees
(the `trim` argument). varPro barely tested it, so its zero z says
nothing about whether it matters.
[`varpro_coverage()`](https://ehrlinger.github.io/ggRandomForests/reference/varpro_coverage.md)
reports the same coverage as a table, with a per-variable roll-up for
one-hot factors and a noise-based cutoff.

### Partial dependence with `gg_partial_varpro()`

The ranking view tells you *which* variables matter. Partial dependence
asks the next question: *how* does the response change with a variable,
holding the others fixed?
[`gg_partial_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_varpro.md)
wraps
[`varPro::partialpro()`](https://www.randomforestsrc.org/reference/partialpro.html)
and returns a tidy frame of parametric, non-parametric, and causal
partial-dependence curves.

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
gg_pd <- if (is.null(.vp$pd_boston)) {
  gg_partial_varpro(object = v_boston)
} else {
  .vp$pd_boston
}
plot(gg_pd, type = c("parametric", "nonparametric", "causal"))
```

![](varpro_files/figure-html/boston-gg-partial-varpro-1.png)

Each panel is a single predictor. The three curves correspond to the
three estimators varPro carries (parametric, non-parametric, and
causal); read them as a sensitivity analysis.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws only the
first two by default, because `causal` is a contrast that starts at zero
rather than a level, so we ask for all three here. When all three agree,
you have a stable signal; when the causal curve diverges from the
others, that’s a hint that the variable’s observed relationship with the
response may be partly driven by its correlation with other predictors
in the rule regions, not by a direct effect.

Because `partialpro()` operates within the *local* neighborhoods defined
by the release rules, these curves reflect what happens in the part of
the predictor space the forest actually visited, not a global
extrapolation from a fitted model. That is both a strength (no
out-of-distribution extrapolation) and a limit (sparse regions of the
predictor space will have wider effective intervals, even if the plot
doesn’t always show them explicitly).

### Per-rule lasso refinement with `gg_beta_varpro()`

[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)’s
ranking is built from the release-rule contrast.
[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md)
re-asks the question variable by variable inside each rule: it fits a
one-predictor lasso of the response on the released variable, restricted
to the OOB observations in that rule’s region. The fitted coefficient
(call it a “local β”) captures the variable’s linear effect *within that
rule’s neighborhood*, not globally. Aggregating `mean(|β|)` across rules
gives one number per variable: a regression-coefficient-flavoured
importance, not a VIMP score, and not a global slope.

A variable with a strong nonlinear global relationship may have locally
small β values inside any single rule (the local-standardization step
within each rule normalizes the scale), but many rules will fire on it,
so the aggregated mean is still large. Conversely, a variable with a
nearly linear global effect will concentrate most of its weight in a
handful of rules, and the between-rule variability in β will be low.

Because `beta.varpro()` is expensive (a `glmnet` per rule), the wrapper
accepts a pre-computed `beta_fit` so you can iterate on selection,
cutoff, or class choice without re-fitting.

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
b_boston <- if (is.null(.vp$b_boston)) {
  varPro::beta.varpro(v_boston)
} else {
  .vp$b_boston
}
```

``` r

plot(gg_beta_varpro(v_boston, beta_fit = b_boston))
```

![](varpro_files/figure-html/boston-gg-beta-varpro-1.png)

Compare against
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)
above. Disagreement is the diagnostic signal: a variable that ranks high
here but low there is one whose local linear effect inside many rules is
real even when the release contrast is modest.

### Unsupervised views: see the uvarpro article

The wrappers so far all score variables against a response. varPro also
has an unsupervised mode:
[`varPro::uvarpro()`](https://www.randomforestsrc.org/reference/uvarpro.html)
grows a forest on the predictor matrix alone, and three more wrappers
read off that fit:
[`gg_udependent()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_udependent.md)
draws the cross-variable dependency network,
[`gg_beta_uvarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_uvarpro.md)
ranks the variables by their entropy contribution, and
[`gg_sdependent()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_sdependent.md)
marks the cut between signal and noise. Because there is no outcome in
play, they get their own short walk-through in the companion [uvarpro
article](https://ehrlinger.github.io/ggRandomForests/articles/uvarpro.html)
on the package website.

### Anomaly scoring with `gg_isopro()`

Variable importance is one axis; *observation* outlierness is another.
[`gg_isopro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_isopro.md)
wraps
[`varPro::isopro()`](https://www.randomforestsrc.org/reference/isopro.html)
(an isolation-forest variant that scores how anomalous each training row
looks) and renders the result as a ranked elbow plus a density of the
scores. The score is on `[0, 1]`; the wrapper’s convention is “higher =
more anomalous” (opposite of varPro’s native polarity; the wrapper flips
it for consistency).

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
iso_boston <- if (is.null(.vp$iso_boston)) {
  varPro::isopro(data = Boston[, setdiff(names(Boston), "medv")],
                 method = "rnd", sampsize = 256, ntree = 50)
} else {
  .vp$iso_boston
}
```

``` r

plot(gg_isopro(iso_boston))
```

![](varpro_files/figure-html/boston-gg-isopro-1.png)

The elbow flags rows that diverge from the bulk. Pair with the domain:
anomalous in feature space is not the same as wrong, but it’s often
where the most interesting cases live. In a regression context, a
high-scoring row is one that the isolation forest isolated quickly
because its feature combination is rare; it may or may not be an outlier
in the response. Anomaly scoring and residual analysis answer different
questions, and it’s worth doing both.

`isopro()` scores are not calibrated to a universal scale: a score of
0.7 in one dataset is not comparable to 0.7 in another. What matters is
the relative ordering within a dataset and the shape of the elbow: a
sharp kink at a small number of observations is a cleaner signal than a
gradual slope that never levels off.

### Local importance with `gg_ivarpro()`

The wrappers so far aggregate across observations.
[`gg_ivarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ivarpro.md)
does the opposite: it returns one value per (observation, variable)
pair, the local slope of the forest’s prediction in variable *v* near
observation *i*. The aggregate view is a distribution of those local
importances per variable; the per-observation view is a horizontal bar
of one row’s local importances across variables.

`ivarpro()` is the most expensive call in varPro, so the wrapper accepts
a pre-computed `ivarpro_fit` for reuse across views.

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
iv_boston <- if (is.null(.vp$iv_boston)) {
  varPro::ivarpro(v_boston)
} else {
  .vp$iv_boston
}
```

``` r

plot(gg_ivarpro(v_boston, ivarpro_fit = iv_boston))
```

![](varpro_files/figure-html/boston-gg-ivarpro-distribution-1.png)

``` r

plot(gg_ivarpro(v_boston, ivarpro_fit = iv_boston, which_obs = 1L))
```

![](varpro_files/figure-html/boston-gg-ivarpro-which-obs-1.png)

The distribution view tells you which variables drive predictions
*across* observations. The per-observation view answers the same
question for a specific case, useful for explaining one prediction back
to whoever asked.

Each value is a slope. For every rule that holds the observation
out-of-bag, `ivarpro()` drops the rule’s restriction on one variable,
fits a straight line to the forest’s predictions near the rule’s center,
and averages those slopes over the rules. A bar to the right says the
predicted value rises with that variable around this row, a bar to the
left says it falls. It is not a Shapley value, and the bars do not add
up to the prediction. Cases that are well-represented in the training
data (dense rule coverage) will have sharper attribution than cases in
sparse regions of the predictor space.

## Classification: iris

Iris is a small data set (150 rows, four predictors, three response
classes), and here that is an advantage: every figure renders in under a
second, and the structure is well-understood enough that any strange
behavior stands out. It is also a good stress-test for the conditional
importance path: petal length and petal width separate *setosa* from
everything else very cleanly, but the *versicolor*/*virginica* boundary
is much softer. A method that only reports unconditional importance
would lump both cases together; the conditional decomposition should
show the asymmetry.

Two fits: a binary problem (drop *setosa*, positive class = *virginica*)
and the full three-class problem.

``` r

iris_binary <- iris[iris$Species != "setosa", ]
iris_binary$Species <- droplevels(iris_binary$Species)
set.seed(20260527L)
# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
v_iris_binary <- if (is.null(.vp$v_iris_binary)) {
  varPro::varpro(Species ~ ., data = iris_binary, ntree = 50)
} else {
  .vp$v_iris_binary
}
```

``` r

set.seed(20260527L)
# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
v_iris_multi <- if (is.null(.vp$v_iris_multi)) {
  varPro::varpro(Species ~ ., data = iris, ntree = 50)
} else {
  .vp$v_iris_multi
}
```

### Class-conditional importance with `gg_varpro(conditional = TRUE)`

For a classification forest,
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)
can split the importance view into one facet per class. Variables keep
the unconditional sort order so rows line up across facets; read along a
row to see which class a variable is informative for.

The conditional importance uses `$conditional.z` from the varPro fit:
per-class release-rule contrasts computed within the same rule regions
as the unconditional score, but with the local estimator replaced by a
per-class probability. A variable that separates one class from the rest
will have a high `$conditional.z` for that class and a near-zero or even
negative value for the others. The unconditional score in
`$unconditional` is the average, and can mask class-specific effects,
which is why the `conditional = TRUE` faceted view exists.

This fit is cached without its forest to keep the package small, so the
chunk scores the rules stored at fit time (`local.std = FALSE`). The
default re-samples rules from the forest, which a cached fit no longer
has.

``` r

plot(gg_varpro(v_iris_multi, conditional = TRUE, local.std = FALSE))
```

![](varpro_files/figure-html/iris-multi-gg-varpro-conditional-1.png)

### Partial dependence: `gg_partial_varpro()` on classification

On a classification fit
[`gg_partial_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_varpro.md)
defaults to the **probability scale** (`scale = "auto"` resolves to
`"prob"`): each predictor’s curve is the predicted probability of the
*target class*, by default the last factor level (here *virginica*),
selectable with `target =`.
[`varPro::partialpro()`](https://www.randomforestsrc.org/reference/partialpro.html)
works internally on the log-odds of that class; the wrapper
back-transforms each observation to a probability *before* averaging, so
the curve is the mean predicted probability (not the probability of the
mean log-odds). On this bounded $`[0, 1]`$ scale only the parametric and
non-parametric curves are shown; the `causal` contrast is a log
odds-ratio, not a level, so it cannot share the probability axis (use
`scale = "logodds"` to see it). `scale = "odds"` and `"logodds"` give
the same relationship on the odds and log-odds scales.

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
gg_pd_iris <- if (is.null(.vp$pd_iris_multi)) {
  gg_partial_varpro(object = v_iris_multi)
} else {
  .vp$pd_iris_multi
}
plot(gg_pd_iris)
```

![](varpro_files/figure-html/iris-multi-gg-partial-varpro-1.png)

Read each panel as: “as predictor X changes from low to high, how does
the probability of the target class shift?” Patterns that match the
underlying biology (e.g. petal length separating *virginica* from the
others) act as a sanity check on the forest.

### Per-class lasso refinement with `gg_beta_varpro()`

On a classification fit,
[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md)
returns one row per (variable, class) pair. For a binary fit,
`which_class = NULL` defaults to the last factor level (the positive
class), so the headline view is a single panel of that class.[^1]

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
b_iris_binary <- if (is.null(.vp$b_iris_binary)) {
  varPro::beta.varpro(v_iris_binary)
} else {
  .vp$b_iris_binary
}
```

``` r

plot(gg_beta_varpro(v_iris_binary, beta_fit = b_iris_binary))
```

![](varpro_files/figure-html/iris-binary-gg-beta-varpro-1.png)

For a multi-class fit, the default view is faceted by class with each
class sharing the row order set by the unified ranking, same trick as
`gg_varpro(conditional = TRUE)`.

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
b_iris_multi <- if (is.null(.vp$b_iris_multi)) {
  varPro::beta.varpro(v_iris_multi)
} else {
  .vp$b_iris_multi
}
```

``` r

plot(gg_beta_varpro(v_iris_multi, beta_fit = b_iris_multi))
```

![](varpro_files/figure-html/iris-multi-gg-beta-varpro-1.png)

`which_class = "<level>"` collapses the faceted view to a single class
when you want it.

## Survival: PBC

Survival is the family where the varPro toolchain shows its limits, and
being explicit about those limits is more useful than pretending they
don’t exist. The forest-fitting and the family-agnostic wrappers all
work, and so does individual importance
([`gg_ivarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ivarpro.md));
the lasso-refined wrapper doesn’t, because the underlying
[`varPro::beta.varpro()`](https://www.randomforestsrc.org/reference/utilities_internal.html)
call doesn’t yet extend to right-censored outcomes. A per-rule local
lasso for a censored response requires a local partial-likelihood or
Nelson-Aalen estimator in place of the regression/classification local
estimator; the design work for that is tracked but not yet landed.

What does work is the core release-rule importance, partial dependence
(survival probability $`S(\tau)`$ and RMST through the release-rule
engine, plus cumulative hazard via the embedded `$rf` survival forest),
and anomaly scoring on the predictor matrix. For many applied problems,
those three views cover the questions you want to answer.

The PBC (primary biliary cirrhosis) dataset from `randomForestSRC` has
418 patients, 17 predictors, and a Surv-encoded outcome of days to death
(`status` is 1 for death and 0 for censored; the 25 transplants are
coded as censored). We use a five-predictor subset (`age`, `albumin`,
`bili`, `edema`, `platelet`) so the vignette fits quickly. For a full
analysis including time-dependent covariates, Lee et al.
([2021](#ref-Lee:2021)) demonstrates the boosted nonparametric hazard
framework that varPro’s survival path draws on.

``` r

library(survival)
data(pbc, package = "randomForestSRC")
pbc_small <- pbc[, c("days", "status", "age", "albumin", "bili",
                     "edema", "platelet")]
pbc_small <- na.omit(pbc_small)
set.seed(20260527L)
# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
v_pbc <- if (is.null(.vp$v_pbc)) {
  varPro::varpro(Surv(days, status) ~ ., data = pbc_small, ntree = 50)
} else {
  .vp$v_pbc
}
```

### Variable importance: `gg_varpro()`

As with the iris fit, the cached survival fit has no forest, so it is
scored on its fit-time rules (`local.std = FALSE`). The axis is then raw
importance rather than z.

``` r

plot(gg_varpro(v_pbc, local.std = FALSE))
```

![](varpro_files/figure-html/pbc-gg-varpro-1.png)

### Partial dependence: `gg_partial_varpro()` on survival

For survival
[`gg_partial_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_varpro.md)
defaults to **survival probability** (`scale = "auto"` resolves to
`"surv"`): each curve is $`S(\tau \mid x)`$, the predicted probability
of surviving past a horizon $`\tau`$, computed through `partialpro()` on
the same release-rule (UVT) engine as the regression and classification
fits. The curve is bounded in $`[0, 1]`$ and read in the model’s own
time units.

When you do not supply `time`, $`\tau`$ defaults to the **median
follow-up time** of the fit. Because that horizon is derived from the
data it is always in the model’s units and cannot be mis-specified the
way a hand-typed number can. A units mismatch (days vs. years) is the
classic survival partial-plot trap, and a data-driven default sidesteps
it. The resolved $`\tau`$ is shown in the axis label and reported with a
message; pass `time = tau` to choose another horizon. As on the
classification probability scale, the `causal` contrast is hidden here
(use `scale = "rmst"` or `"mortality"` to see it).

Other survival scales are explicit opt-ins: `scale = "rmst"` gives
restricted mean survival time RMST$`(\tau)`$ (also on the release-rule
engine, with the same median-follow-up default $`\tau`$), and
`scale = "mortality"` keeps the unbounded ensemble-mortality score
([Ishwaran et al. 2008](#ref-Ishwaran:2007a)); it is a relative-risk
index, *not* a survival probability.

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
gg_pd_pbc <- if (is.null(.vp$pd_pbc)) {
  gg_partial_varpro(object = v_pbc)
} else {
  .vp$pd_pbc
}
plot(gg_pd_pbc)
```

![](varpro_files/figure-html/pbc-gg-partial-varpro-1.png)

### Anomaly scoring: `gg_isopro()` on the X-matrix

Because `isopro()` only sees the predictor matrix, it doesn’t care about
the family. The same call from the Boston anomaly-scoring section works
here.

``` r

# Precomputed offline (see precompute_varpro.R); falls back to a live fit.
iso_pbc <- if (is.null(.vp$iso_pbc)) {
  varPro::isopro(data = pbc_small[, c("age", "albumin", "bili", "platelet")],
                 method = "rnd", sampsize = 256, ntree = 50)
} else {
  .vp$iso_pbc
}
plot(gg_isopro(iso_pbc))
```

![](varpro_files/figure-html/pbc-isopro-1.png)

### Local importance: `gg_ivarpro()` on survival

[`gg_ivarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ivarpro.md)
works on a survival fit as it does on a regression fit. The prediction
it explains is the forest’s ensemble mortality, so a positive value
means predicted mortality rises with that variable near that patient,
and higher is worse. Mortality is a relative-risk score, not a
probability, and the slopes are in its units.

### Not available for survival: `gg_beta_varpro`

[`varPro::beta.varpro()`](https://www.randomforestsrc.org/reference/utilities_internal.html)
errors on survival fits in the current release (it only supports `regr`
and `class`), so there is no lasso-beta importance for a survival
outcome, where the response records an event time and whether the event
was observed.

If you call the wrapper on a survival fit, the error names the
unsupported family. The family-support matrix in the closing reference
section records this. For survival fits, use the parts of the toolkit
that do work:
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md),
[`gg_partial_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_varpro.md),
[`gg_ivarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ivarpro.md),
and
[`gg_isopro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_isopro.md).

## Small or sparse data

varPro’s defaults suit a large data set, where every candidate variable
gets many chances to be tested. On a small one, or one with many rare
factor levels, some variables are barely tested and the output does not
say which. The companion article on the package website, [*varPro on
small or sparse
data*](https://ehrlinger.github.io/ggRandomForests/articles/varpro-small-data.html),
works through the full PBC data with permuted noise columns added. It
covers which variables varPro actually tested
([`varpro_coverage()`](https://ehrlinger.github.io/ggRandomForests/reference/varpro_coverage.md)),
what a z of zero means, how much the `trim` and the 0.79 cutoff change
the answer, checking a screen against noise, and what partial dependence
can and cannot say on small data: the bands are not confidence
intervals, survival horizons snap to event times, and a factor is
partialled one level at a time.

## Cross-cutting reference

### Family-support matrix

| Wrapper | regr | class | surv | regr+ |
|----|----|----|----|----|
| `gg_partial_varpro` | ✓ | ✓ (prob) | ✓ (S(τ); rmst/mortality/chf) | ✗ (not audited) |
| `gg_varpro` | ✓ | ✓ (`conditional = TRUE`) | ✓ | ✗ (errors) |
| `gg_isopro` | ✓ (X) | ✓ (X) | ✓ (X) | ✓ (X) |
| `gg_beta_varpro` | ✓ | ✓ | ✗ (upstream stop) | ✗ (not supported) |
| `gg_ivarpro` | ✓ | ✓ | ✓ (mortality) | ✗ (not supported) |

The lower-right cells mark combinations that the current wrappers do not
support. Here, `regr+` is varPro’s label for multivariate regression.

### Which variables can you actually get?

A `varpro` fit narrows your predictors twice, and telling the two
narrowings apart matters the moment you want a partial-dependence curve
for a variable that didn’t make the ranking.

Three components carry three different counts:

| Component | What it holds |
|----|----|
| `object$x` | every predictor you handed to `varpro()` |
| `object$xvar.names` | the variables [`varPro::partialpro()`](https://www.randomforestsrc.org/reference/partialpro.html) can reach |
| `varPro::get.topvars(object)` | the reported ranking, and the default for `xvar.names` |

For the Boston fit above:

``` r

c(handed_in = ncol(v_boston$x),
  reachable = length(v_boston$xvar.names),
  reported  = length(varPro::get.topvars(v_boston)))
```

    handed_in reachable  reported
           13        13        13 

All three coincide. This fit uses the completeness settings recommended
below, so every predictor is reachable and the ranking runs to its tail
instead of stopping at the screened top. That is what fitting with both
screens off buys you, and it is why the counts here are boring. On
varPro’s defaults they come apart, which the rest of this section is
about.

Even where the ranking is the shorter list, a curve for a variable
outside it is a matter of naming it:

``` r

varPro::partialpro(v_boston, xvar.names = c("lstat", "age", "zn"))
```

`partialpro()` computes `get.topvars()` only to use as a default. Name
`xvar.names` yourself and the ranking is ignored.

The second narrowing is the one that surprises people. Guided
tree-splitting (`split.weight = TRUE`, the default) weights every
variable first, by a lasso and a preliminary forest. It drops any column
whose weight is zero, keeps only the `nvar` heaviest (30 by default),
and builds no rule for the rest, so they never land in
`object$xvar.names`. They are gone well before `partialpro()` sees them.
`nvar` counts encoded columns, not the variables you handed in: a factor
with more than two levels enters as one column per level, so a
four-level factor can fill several of the `nvar` places. With `nvar = 2`
the two survivors can both be levels of one factor, leaving every other
predictor without a rule. The binary iris fit, left on varPro’s defaults
so it has something to show, is this in miniature:

``` r

c(handed_in = ncol(v_iris_binary$x),
  reachable = length(v_iris_binary$xvar.names))
```

    handed_in reachable
            4         3 

Four predictors go in and one of them never becomes a candidate. With p
in the hundreds the gap is not small.

One sharp edge. `partialpro()` matches your `xvar.names` against
`object$xvar.names` and drops whatever it cannot find. Ask for twelve
variables and you may get ten back. From varPro 3.3.0 it warns and names
them, but only after the computation has run. A misspelled name behaves
the same way. To find out before you spend the time, check:

``` r

pd <- varPro::partialpro(v_boston, xvar.names = my_vars)
setdiff(my_vars, names(pd))   # anything here was dropped
```

For a complete view, where every predictor is reachable, fit with the
split weights off:

``` r

varPro::varpro(medv ~ ., data = Boston, split.weight = FALSE)
```

`split.weight = FALSE` is the one that lifts the ceiling. With guided
splitting off, and no custom weights, every predictor stays a candidate
and lands in `object$xvar.names`, so `partialpro()` can reach them all.
Eligible is not the same as tested. A predictor still needs release
rules that score it, and with few trees, or a predictor the forest
rarely splits on, it can come back with no score at all.
[`varpro_coverage()`](https://ehrlinger.github.io/ggRandomForests/reference/varpro_coverage.md)
tells the two apart. It is safer than it sounds: the partial curve of a
variable that was already reachable barely moves, because you are
changing which variables compete for splits, not the local effect the
release rules estimate for a strong one. What changes is varPro’s
importance ranking: the filter no longer stops the weak variables from
earning a score, so read the ranking off a screened fit when a screened
ranking is what you are after. With the weights off, varPro also tries
every predictor at every split (`mtry = Inf`) unless you pass `mtry`;
the “varPro on small or sparse data” article shows why you should lower
it.

Two ways to fit, then, for two questions. Keep varPro’s defaults when
you want the parsimonious set: the variables that carry the signal,
ranked. Turn the weights off for the exploratory sweep, where you would
rather see every predictor and filter by your own judgment than let the
screen decide, and where a variable that scores weakly can still be the
one that turns out to matter. `nvar` is not a red herring. On a guided
fit it is the ceiling on how many predictors compete at all, since no
rule is built for a variable outside it. Raising it is the alternative
to `split.weight = FALSE` when you want to keep the guidance. `sparse`
only changes how strongly the weights favour the leaders, and with
`split.weight = FALSE` no weights are computed, so it does nothing. The
exception is `split.weight.custom`. Custom weights override
`split.weight = FALSE`: columns they weight zero or leave out are cut,
`nvar` applies, and `sparse` changes the weights again. Drop them too
when you want every predictor eligible.

### Factor-level ordering

Across
[`gg_vimp()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md),
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md),
[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md)
and
[`gg_ivarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ivarpro.md),
rows come most-important-first, but the variable column (`vars` in
[`gg_vimp()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md),
`variable` elsewhere) is a factor whose levels run the other way: the
most important variable is the *last* level. For classification the
three varPro extractors rank on importance aggregated across classes,
while
[`gg_vimp()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)
ranks each variable by its largest VIMP over the `all` and per-class
columns. After
[`coord_flip()`](https://ggplot2.tidyverse.org/reference/coord_flip.html)
the last level sits at the top of the plot, and faceted views share one
row order across panels. If you re-shape the frame downstream and want
the order preserved, keep the variable column as a factor rather than
coercing to character.

### Caching the expensive calls

[`varPro::beta.varpro()`](https://www.randomforestsrc.org/reference/utilities_internal.html)
and
[`varPro::ivarpro()`](https://www.randomforestsrc.org/reference/ivarpro.html)
are the two heavy calls. Both wrappers accept a pre-computed fit
(`beta_fit`, `ivarpro_fit`) so you can iterate on selection, observation
index, or cutoff without re-fitting the lasso or the local-importance
machinery. The vignette uses this throughout: each heavy fit is computed
once and passed in for every figure. To keep the `R CMD check` rebuild
fast, those fits are precomputed by `precompute_varpro.R` and loaded
from `varpro_precomputed.rds`; when the file is absent, each chunk fits
live instead.

Provenance carries `precomputed = TRUE` when a fit was passed in through
`beta_fit` or `ivarpro_fit`, so downstream tooling can tell the two
paths apart.

### Provenance shape

`attr(., "provenance")$cutoff` is always a *named numeric vector* across
the toolkit:

- regression: length 1, named `"regr"`
- classification: length K, named with the response factor levels

Downstream code that picks a value should read it as a vector
(`prov$cutoff[[class_name]]` or `prov$cutoff[[1]]`), not as a scalar.
This contract was established in v2.7.3.9012 (PR \#98).

## Further reading

The release-rule framework is laid out in Lu and Ishwaran
([2024](#ref-Lu2024varpro)). Worked implementation examples and the full
API are at the [varPro tools reference
site](https://www.varprotools.org/articles/getstarted.html).

The ensemble-mortality scale (`scale = "mortality"`), one of the
survival partial-dependence options alongside the default survival
probability, is introduced in Ishwaran et al.
([2008](#ref-Ishwaran:2007a)) (the Annals of Applied Statistics methods
paper for random survival forests); the R-package side is described in
Ishwaran and Kogalur ([2007](#ref-Ishwaran:2008)). The boosted
nonparametric hazard framework that informs varPro’s survival path
(including the treatment of time-dependent covariates) is in Lee et al.
([2021](#ref-Lee:2021)).

Each wrapper’s help page carries a “What this is doing” section that
goes one level deeper than this vignette.

## References

Ishwaran, Hemant, and Udaya B. Kogalur. 2007. “Random Survival Forests
for R.” *R News* 7 (2): 25–31.

Ishwaran, Hemant, and Udaya B. Kogalur. 2026. *Model-Independent
Variable Selection via the Rule-Based Variable Priority*.
<https://cran.r-project.org/package=varPro>.

Ishwaran, Hemant, Udaya B. Kogalur, Eugene H. Blackstone, and Michael S.
Lauer. 2008. “Random Survival Forests.” *The Annals of Applied
Statistics* 2 (3): 841–60. <https://doi.org/10.1214/08-AOAS169>.

Lee, D. K., N. Chen, and H. Ishwaran. 2021. “Boosted Nonparametric
Hazards with Time-Dependent Covariates.” *The Annals of Statistics* 49
(4): 2101–28. <https://doi.org/10.1214/20-AOS2028>.

Lu, M., and H. Ishwaran. 2024. “Model-Independent Variable Selection via
the Rule-Based Variable Priority.” *arXiv Preprint*.
<https://arxiv.org/abs/2409.09003>.

[^1]: The same code pattern applies to clinical binary outcomes such as
    30-day mortality: drop the negative class, set the event class as
    the last factor level, and read the figure for the event panel.
