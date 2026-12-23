* `gg_ivarpro()` accepts survival fits. The values are local slopes of the
  forest's ensemble mortality, so a positive one means predicted mortality
  rises with the variable near that observation. The columns match a
  regression fit's. The error for a `regr+` fit names the three supported
  families.
* The `gg_ivarpro()` documentation and the varPro vignette now describe
  `local_imp` as what `varPro::ivarpro()` returns, a signed local slope of the
  forest's prediction. They had called it a release-rule contribution, and had
  called `scale = "local"` unit-free; it is in the units of the prediction.
* `gg_ivarpro()` no longer drops factor predictors. `varPro::ivarpro()` scores
  each level of a factor with more than two levels as its own column, and the
  wrapper looked only for the original name, so the factor vanished without a
  message. Each level is now its own `variable` (`ga`, `gb`, `gc` for a factor
  `g`). This also changes the default cutoff for such fits, which averages
  over the levels now included.
* `plot.gg_udependent()` draws arrowheads on a directed graph. Node labels have
  a white background again (ggplot2 4.0 had made it transparent) and sit just
  above their nodes, so a node's color and size stay visible. Labels at the
  edge of the panel are no longer cut off.
