* `gg_ivarpro()` accepts survival fits. The values are local slopes of the
  forest's ensemble mortality, so a positive one means predicted mortality
  rises with the variable near that observation. The columns match a
  regression fit's. The error for a `regr+` fit names the three supported
  families.
* The `gg_ivarpro()` documentation and the varPro vignette now describe
  `local_imp` as what `varPro::ivarpro()` returns, a signed local slope of the
  forest's prediction. They had called it a release-rule contribution, and had
  called `scale = "local"` unit-free; it is in the units of the prediction.
* `plot.gg_udependent()` draws arrowheads on a directed graph. Node labels have
  a white background again (ggplot2 4.0 had made it transparent) and sit just
  above their nodes, so a node's color and size stay visible. Labels at the
  edge of the panel are no longer cut off.
