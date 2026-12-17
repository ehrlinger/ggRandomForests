# Precompute the SHAP values in the classification vignette.
#
# Why this file exists: CRAN declined 4.1.0 at the incoming pretest for an
# overall check time just over ten minutes, with the vignette rebuild the
# largest step. The `shap-fit` chunk (gg_shap() for the virginica
# probability, 30 background draws) is the slowest chunk in this vignette.
# Loading the result from disk removes that cost.
#
# The vignette still shows the gg_shap() call. It loads this bundle only when
# the bundle's OOB predictions match the forest it has just grown, so a
# randomForestSRC upgrade that grows a different forest from the same seed
# falls back to computing SHAP live. The bundle also carries the RNG state
# after the live call, so every later chunk sees the same stream either way.
#
# Run from the package root:
#   Rscript vignettes/precompute_classification.R

if (requireNamespace("ggRandomForests", quietly = TRUE)) {
  suppressMessages(library(ggRandomForests))
} else if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(export_all = FALSE, helpers = FALSE,
                    attach_testthat = FALSE)
} else {
  stop("Install ggRandomForests (or pkgload for dev builds) to run this script.")
}

for (pkg in c("randomForestSRC", "kernelshap")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install '", pkg, "' to run this script.", call. = FALSE)
  }
}

# Same settings, data and calls as the vignette's setup, data-load, rfsrc-fit
# and shap-fit chunks.
old_opts <- options(mc.cores = 1, rf.cores = 1)
data(iris)

set.seed(42)
rfsrc_iris <- randomForestSRC::rfsrc(Species ~ ., data = iris,
                                     ntree = 100, importance = "permute",
                                     err.block = 5)

set.seed(43)
gg_shp <- gg_shap(rfsrc_iris, bg_n = 30, which.class = 3)

saveRDS(
  list(oob = rfsrc_iris$predicted.oob,
       gg_shp = gg_shp,
       seed = .Random.seed),
  file.path("vignettes", "classification_precomputed.rds"),
  compress = "xz"
)
options(old_opts)

message("wrote vignettes/classification_precomputed.rds")
