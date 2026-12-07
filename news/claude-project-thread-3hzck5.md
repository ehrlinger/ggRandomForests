* The `gg_rhf_importance()` priority-matrix snapshot is drawn with varPro
  3.4.0 and skips on older varPro. `randomForestRHF::varpro.cache.rhf()`
  builds its rule cache with `varPro::varpro.strength()`, which 3.4.0
  changed, so the plot moves with it. Tests only; no user-visible change.
