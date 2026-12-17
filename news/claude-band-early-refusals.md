* `gg_partial_rfsrc(band = TRUE)` now stops at once for a forest grown with
  `bootstrap = "by.user"` or a `sampsize` per class, whose settings a
  subsample refit cannot carry. It used to grow nothing and return a band of
  `NA` with a warning for each variable.
