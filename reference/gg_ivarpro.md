# Individual (local) variable importance from a varPro fit

Tidy wrapper around
[`varPro::ivarpro()`](https://www.randomforestsrc.org/reference/ivarpro.html)
for regression, classification and survival fits. Each value is a local
slope: how the forest's prediction for one observation changes as one
variable changes. Returns one row per (observation, variable) pair where
the local-importance cell is non-NA; classification adds a `class`
column. `which_obs` collapses to a per-observation profile;
`which_class` collapses to a single class. Optional `ivarpro_fit`
argument lets callers cache the expensive `ivarpro()` call.

## Usage

``` r
gg_ivarpro(
  object,
  ...,
  which_obs = NULL,
  which_class = NULL,
  cutoff = NULL,
  ivarpro_fit = NULL
)
```

## Arguments

- object:

  A `varpro` fit from
  [`varPro::varpro()`](https://www.randomforestsrc.org/reference/varpro.html)
  (regression, classification or survival family).

- ...:

  Forwarded to
  [`varPro::ivarpro()`](https://www.randomforestsrc.org/reference/ivarpro.html)
  when `ivarpro_fit = NULL`; ignored otherwise (with a warning).
  Documented forwardables: `adaptive`, `cut`, `cut.max`, `ncut`, `nmin`,
  `nmax`, `noise.na`, `max.rules.tree`, `max.tree`, `use.loo`,
  `use.abs`, `scale`.

- which_obs:

  Optional integer scalar; 1-based row index into the training data.
  `NULL` (default) returns the aggregate view.

- which_class:

  Optional response level name. `NULL` default on a binary
  classification fit resolves to the last factor level (positive-class
  convention), or to the one level that has a profile when the fit was
  not mirrored. Ignored with a warning on regression and survival fits.

- cutoff:

  Selection threshold on `|local_imp|`. `NULL` (default) resolves to the
  per-class `mean(|local_imp|)` (or per-frame mean for regression and
  survival). A numeric scalar broadcasts. A named numeric vector (names
  a subset of class levels) overrides per class with fallback to the
  per-class mean for missing names.

- ivarpro_fit:

  Optional pre-computed
  [`varPro::ivarpro()`](https://www.randomforestsrc.org/reference/ivarpro.html)
  result for the same `object`. Shape-validated.

## Value

A `data.frame` of class `c("gg_ivarpro", "data.frame")`. Regression and
survival: columns `obs / variable / local_imp / selected`.
Classification: long-format with an extra `class` column. `variable` is
a factor whose levels run in ascending `mean(|local_imp|)` across all
rows, most important last (the unified ranking axis shared across facets
/ panels).

## Note

Multivariate regression (`regr+`) fits are not supported. The
unsupported-family path reports the family it received.

## What this is doing

`ivarpro()` explains the forest's own out-of-bag predictions, one
observation at a time. Its scores are local slopes (Lu and Ishwaran call
them gradients): how the prediction changes as one predictor changes,
near that observation. They are not the release-rule contrasts that
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)
summarizes, although they are computed on the same rules.

Each forest rule marks out a region. To study one predictor, `ivarpro()`
drops the rule's restrictions on that predictor and keeps the others,
which adds observations to the comparison group. For a continuous
predictor it then fits a straight line to the predictions of the
observations near the rule's center and keeps the slope. For a 0/1
predictor the slope is the difference in mean prediction between the two
levels. With `use.loo = TRUE` (the default), leave-one-out prediction
error chooses how wide that neighborhood is. Each rule's slope goes to
the rule's out-of-bag members, and an observation's score is the average
over the rules that apply to it.

No permutation and no synthetic data: every slope is fitted to observed
rows. This is the property that separates the varPro family from the
permutation (or anti-split) importance that
[`gg_vimp()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)
reports.

## What `local_imp` actually is (pedantic)

`local_imp[i, v]` is the **average local slope** of the prediction in
variable `v` for observation `i`, NOT a permutation importance and NOT a
SHAP value: a row's scores do not add up to its prediction. **Sign
carries direction**: positive means the prediction rises with `v` near
observation `i`, negative means it falls. **Magnitude depends on
`scale`**. `scale = "local"` (the default) multiplies the slope by the
predictor's spread in the neighborhood, and `scale = "global"` by its
standard deviation over the training data; both are in the units of the
prediction. `scale = "none"` leaves the slope per unit of the predictor,
so variables in different units cannot be ranked against each other.
`use.abs = TRUE` averages absolute slopes and discards the direction.

The matrix is **heavily sparse**: an observation is scored only by rules
that hold it out-of-bag, and only where there are enough observations to
fit a slope. On real data, per-variable NA fractions of 50-95% are
common. Comparison with
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)
(aggregate split-strength) and
[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md)
(per-rule lasso beta) is diagnostic: a variable that's important
globally but has a flat slope for a specific case is interesting; the
inverse (steep locally but unimportant globally) flags a regime-specific
signal.

## Survival

For a survival fit the prediction is the forest's ensemble mortality, a
relative-risk score and not a probability. A positive `local_imp` means
predicted mortality rises with the variable near that observation, so
higher is worse. The output has the same columns as a regression fit.
This holds for a `varpro()` fit with a single `rmst` horizon too: it is
still a survival fit, and the scores explain mortality, not RMST. A
`varpro()` fit to several RMST horizons is multivariate regression
(`regr+`), which this wrapper does not support.

## What's in the output

Long-format tidy frame. Regression and survival have columns `obs`,
`variable`, `local_imp`, `selected`. Classification adds a `class`
column (factor in response-level order). `variable` is a factor whose
levels run in ascending `mean(|local_imp|)` across all rows, so the most
important variable is the last level and plots at the top; for
classification that aggregate is across all (obs, class) so every facet
/ panel shows variables in the same row order. NA cells are filtered
out; the source matrix is sparse, and the tidy frame only carries the
cells where local importance is defined.

A factor predictor with more than two levels has one `variable` per
level, named as `varpro()` encodes it: factor `g` with levels `a`, `b`
and `c` appears as `ga`, `gb` and `gc`. The slope for `ga` is the
difference in mean prediction between observations at level `a` and
those at other levels. A two-level factor keeps its own name. To rename
these rows in the plot, give
[`plot.gg_ivarpro()`](https://ehrlinger.github.io/ggRandomForests/reference/plot.gg_ivarpro.md)
labels for the encoded names.

Provenance attribute carries `source`, `family`, `ntree`, `cutoff`
(named numeric vector: length 1 named `"regr"` for regression or
`"surv"` for survival, length K named with class levels for
classification), `cutoff_default`, `use.loo`, `scale`, `n_train`,
`n_obs`, `n_var`, `precomputed`, `xvar.names`, `class_levels`
(classification only), `which_obs`, `which_class`.

## What you use this for

Per-observation interpretation ("which variables drive *this*
prediction?"), variable-selection diagnostics via the aggregate
distribution view, and side-by-side comparison against
[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md)
/
[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md)
to spot variables that matter locally but not globally (or vice versa).

## Caching

`ivarpro()` is **the most expensive call in varPro** (a neighborhood
search for every rule, often minutes on real data). Compute it once and
reuse:

    v   <- varPro::varpro(medv ~ ., data = Boston, ntree = 200)
    iv  <- varPro::ivarpro(v, scale = "local")              # expensive, once
    gg_aggregate <- gg_ivarpro(v, ivarpro_fit = iv)          # cheap
    gg_case1     <- gg_ivarpro(v, ivarpro_fit = iv, which_obs = 1L)

Provenance carries `precomputed = TRUE` when `ivarpro_fit` was supplied.

## Classification

For a classification fit, `ivarpro()` returns a list of K matrices (one
per class) for multi-class, or a flat data.frame for binary. The binary
frame explains one class, named by its `target` attribute and by default
the first factor level. Because the two class probabilities sum to one,
the wrapper derives the other class exactly, as the negated local slopes
(or the same values under `use.abs = TRUE`), so both levels are
available. A `y.external` profile is not a class probability and is not
mirrored: it is kept as a single class, under its target's name when
that is a level and under the last level otherwise. The wrapper stacks
per-class frames into a long-format frame with a `class` column.
`which_class = NULL` returns all classes (binary defaults to the last
factor level, the positive-class convention used by `glm` and `gg_roc`);
`which_class = "<name>"` filters to a single class. `cutoff`
polymorphism mirrors
[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md):
`NULL` is per-class mean(\|local_imp\|), a scalar broadcasts, a named
numeric vector overrides per class with fallback to that class's mean.

## Reproducibility

Byte-for-byte agreement between cached (`ivarpro_fit = iv`) and uncached
(`ivarpro_fit = NULL`) outputs requires reusing the same `ivarpro()`
result. [`set.seed()`](https://rdrr.io/r/base/Random.html) alone is not
sufficient because per-rule LOO subsampling can drift across separate
calls. Reuse `ivarpro_fit` when reproducibility matters.

## References

Lu, M. and Ishwaran, H. (2025). Individual variable priority: a
model-independent local gradient method for variable importance.
*Artificial Intelligence Review*, 58:407.

## See also

[`gg_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_varpro.md),
[`gg_vimp()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md),
[`gg_beta_varpro()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_beta_varpro.md),
[`varPro::ivarpro()`](https://www.randomforestsrc.org/reference/ivarpro.html).

## Examples

``` r
# \donttest{
if (requireNamespace("varPro", quietly = TRUE) &&
    requireNamespace("MASS", quietly = TRUE)) {
  set.seed(1)
  v <- varPro::varpro(medv ~ ., data = MASS::Boston, ntree = 50)
  iv <- varPro::ivarpro(v)
  gg <- gg_ivarpro(v, ivarpro_fit = iv)
  plot(gg)
}

# }
```
