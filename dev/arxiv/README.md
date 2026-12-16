# arXiv technical notes: recovered sources

The two arXiv technical notes were built from package vignettes that were later removed from
`ggRandomForests` after problems shipping them to CRAN. This folder holds their last known
sources, recovered from this repository's git history, as the starting point for rewriting
both notes against ggRandomForests 4.0.0. `dev/` is excluded from the package build
(`^dev$` in `.Rbuildignore`), so nothing here ships.

| arXiv | Version | File | Recovered from |
|---|---|---|---|
| 1501.07196 | v1, 2015-01-28 | `source/regression-2015-01-28.Rmd` | `vignettes/randomForestSRC-Regression.Rmd` at `65b8239` ("Clean up and ready for arXiv submission") |
| 1501.07196 | v2, 2015-02-13 | `source/regression-2015-02-13.Rnw` | `vignettes/randomForestSRC-Regression.Rnw` at `6c28091` ("Move the regression vignette back to latex") |
| 1612.08974 | v1, 2016-12-28 | `source/survival-2016-05-24.Rnw` | `vignettes/randomForestSRC-Survival.Rnw` at `0363491`, the last edit before `c270275` deleted it on 2016-09-07 |

The bibliographies are `vignettes/ggRandomForests.bib` at `6c28091` (`ggRandomForests-2015.bib`)
and at `0363491` (`ggRandomForests-2016.bib`).

## Not yet confirmed

These files are matched to the arXiv versions by commit date and title, not by content.
Before any rewrite starts, diff each against the source bundle arXiv holds ("Download
source" on the abstract page).

- The regression Rnw's `\title` reads "Random Forests for Regression", while the arXiv title
  is "Visually Exploring a Random Forest for Regression". The v2 upload may differ from this
  commit.
- The survival Rnw is byte-identical to the copy restored by the 2017-03-15 revert
  (`2c79fdc`), so no later edit was lost between the two.

## Plan

The update plan lives in the vault note *ggRandomForests arXiv Technical Notes Update Plan*:
pin ggRandomForests 4.0.0, build each note from one Quarto source behind a `params$arxiv`
switch (full-size forests, single-threaded fits, live computation, version check), and log
each correction made while the code is updated.
