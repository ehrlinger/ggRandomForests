* `gg_partial_rfsrc()` gains `band = TRUE`, a pointwise 95% confidence band
  around each continuous partial dependence curve. The forest is grown again
  on `B` subsamples drawn without replacement as
  `randomForestSRC::subsample()` draws them (`subratio`, about 37% of the
  observations by default), each subsample forest is read on the full
  forest's grid, and the band is the curve plus or minus 1.96 delete-d
  jackknife standard errors (Ishwaran and Lu, 2019), the same estimate
  `subsample()` gives for VIMP. The band is pointwise, not simultaneous. It is
  off by default; `B = 100` costs about 37 fits of the full forest.
* `gg_partial_rfsrc()` gains `trim`, and **its default grid changes**: the
  `n_eval` points of a continuous predictor now span its 5th to 95th
  percentile (`trim = 0.05`) instead of its minimum to maximum, where each
  end point rested on a single observation. `trim = 0` restores the old grid.
  The `scale = "chf"` path of `gg_partial_varpro()`, which calls
  `gg_partial_rfsrc()`, trims the same way.
* `plot.gg_partial_rfsrc()` draws the band as a ribbon, and a rug of the
  training values under each continuous curve (`rug = TRUE`, the default),
  so the reader can see where the curve rests on many observations and where
  on few.
