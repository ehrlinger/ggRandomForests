* The "Random Hazard Forests" (`rhf`) and "varPro on small or sparse data"
  (`varpro-small-data`) vignettes are now articles on the pkgdown site only,
  <https://ehrlinger.github.io/ggRandomForests/articles/>, and no longer ship
  with the package. The regression, classification and unsupervised varPro
  vignettes load their slowest results from precomputed files, and three slow
  test files skip on CRAN. Together these bring `R CMD check` back under
  CRAN's ten-minute limit.
