* `gg_partial_rfsrc()` gains `band = TRUE`, a pointwise, nominal 95%
  confidence band around each continuous partial dependence curve. The forest
  is grown again on `B` subsamples drawn without replacement as
  `randomForestSRC::subsample()` draws them (`subratio`, about 37% of the
  observations by default), each subsample forest is read on the full
  forest's grid and, for a survival forest, at exactly its horizons, and the
  band is the curve plus or minus 1.96 delete-d jackknife standard errors
  (Ishwaran and Lu, 2019), the same estimate `subsample()` gives for VIMP.
  It is off by default; `B = 100` costs about 37 fits of the full forest.
  Mortality (`partial.type = "mort"`) has no band, because it scales with the
  number of events a forest sees.
* `gg_partial_rfsrc()` gains `trim`, and **its default grid changes**: the
  `n_eval` points of a continuous predictor now span its 5th to 95th
  percentile (`trim = 0.05`) instead of its minimum to maximum, where each
  end point rested on a single observation. `trim = 0` restores the old grid.
  A grid passed through `newx` is used as given, and a variable that would
  trim to a single value keeps its full range. The `scale = "chf"` path of
  `gg_partial_varpro()`, which calls `gg_partial_rfsrc()`, trims the same way.
* `plot.gg_partial_rfsrc()` draws the band as a ribbon, and a rug of the
  training values inside each continuous curve's range (`rug = TRUE`, the
  default), so the reader can see where the curve rests on many observations
  and where on few. The `scale = "chf"` plots of `gg_partial_varpro()` gain
  the rug too.
