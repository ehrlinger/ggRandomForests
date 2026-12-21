* The regression and survival vignettes now follow the arXiv companion
  papers. The regression vignette grows its forest on the Ames housing sales
  from `modeldata` (now in Suggests) in place of Boston Housing, whose `black`
  variable encodes an assumption about race; the survival vignette uses the
  `peakVO2` heart failure cohort from `randomForestSRC` in place of PBC. Both
  add VIMP intervals from `subsample()`, a learning curve, and the papers'
  white figure theme and colours, and the survival vignette adds a section on
  how many events a survival forest needs. Their slow chunks are precomputed
  by `vignettes/precompute_regression.R` and `precompute_survival.R`, which
  run the vignette's own chunks, so the check-time vignette rebuild stays
  inside CRAN's budget.
