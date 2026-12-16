* The regression, classification and survival vignettes now ask for
  `importance = "permute"`. Since randomForestSRC 2.14.0, `importance = TRUE`
  gives anti-split VIMP, while the prose describes Breiman-Cutler permutation
  VIMP.
* The survival vignette's bilirubin-albumin partial dependence surface now
  passes `xvar2.name = "albumin"`. It previously overwrote `albumin` in
  `newx`, which sets only the evaluation grid, so every row of the surface
  was the same bilirubin curve.
