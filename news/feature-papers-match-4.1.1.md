* `gg_vimp()` accepts a `randomForestSRC::subsample()` result and adds
  columns `se`, `lower` and `upper`: the delete-d jackknife standard error of
  each VIMP (Ishwaran and Lu, 2019, `extract.subsample()`'s `se.jk.Z`) and a
  nominal 95% interval around the full forest's VIMP. `randomForestSRC` gives
  no class-wise standard error, so a classification forest's class sets carry
  `NA` there. `plot.gg_vimp()` draws the interval as an error bar, scaled with
  the bar under `relative = TRUE`. Additive: a forest's frame is unchanged.
* `plot.gg_vimp()` now colors positive VIMP blue (`"steelblue"`) and zero or
  negative VIMP red (`"firebrick"`), and draws the legend only when both signs
  are present. **This changes the default look of every VIMP plot.**
* `plot.gg_error()` gains `min_trees`, to start the curve past the first few
  trees, whose error rests on few out-of-bag cases and sets the y-axis.
* `gg_error()` now drops only the trees with no error recorded in any column,
  for `randomForest` fits as well as `rfsrc` ones, and returns a plain frame
  with no `na.action` attribute, so `plot(gg_error(fit))` needs no cleanup.
  A tree whose error is missing in one column only (one class, or the
  `training = TRUE` curve that `rfsrc` records at the last tree) is kept, and
  `plot.gg_error()` falls back to points only when every line has fewer than
  two.
* `plot.gg_partial()` and `plot.gg_partial_rfsrc()` give the continuous panel
  three quarters of the height when both panels are drawn, and the
  categorical boxes draw no outlier points. `ggplot2 (>= 3.5.0)` is now
  required, for `geom_boxplot(outliers = FALSE)`.
* The vignettes all grow their forests with anti-split VIMP
  (`importance = "anti"`, what `importance = TRUE` means) and say why; the
  regression, classification and survival vignettes used permutation VIMP.
  The regression vignette no longer filters `gg_error()` output and resets
  its class by hand.
* Documentation: the partial dependence band's standard error is described
  as what it is (a subsampling estimate scaled by `subratio` and centered at
  the full forest), without the claim that it errs wide; the `gg_learning()`
  caveats explain why the double-bootstrap point is not the next step of the
  subsample curve and no longer call low-event OOB error pessimistic; the
  `rhf` article says its AUC(t) curves use each subject's covariate path up
  to t, so they are not prospective predictions.
