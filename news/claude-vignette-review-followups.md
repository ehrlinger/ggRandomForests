* When a vignette's precomputed bundle does not match the forest it has just
  grown (a different `randomForestSRC` can grow a different forest from the
  same seed), a CRAN build now uses the bundle and says so in a note, rather
  than refitting the slow chunks live. Builds with `NOT_CRAN=true` still
  recompute. The regression vignette stops with a note when `modeldata` is
  not installed.
