* Every vignette and article that uses a reduced forest (50 or 100 trees)
  now says why in a note: the forests were sized for CRAN's check compute
  budget. The explainability article, at randomForestSRC's default of 500
  trees, gets a note too. Each adds that we treat 500 trees as the bare
  minimum, enough only to check that code runs, and that about 5,000 is
  typical in production.
