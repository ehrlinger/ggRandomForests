# Precompute the SHAP values in the regression vignette.
#
# Why this file exists: the `shap-fit` chunk (gg_shap() on 25 Boston tracts
# with 30 background draws) is the one chunk in the vignette that costs more
# than a second, about 3.3 seconds locally and roughly four times that on
# CRAN's Windows builder. CRAN declined 4.1.0 at the incoming pretest for an
# overall check time just over ten minutes, with the vignette rebuild the
# largest step. Loading the result from disk removes that cost.
#
# The vignette still shows the gg_shap() call. It loads this bundle only when
# the bundle's OOB predictions match the forest it has just grown, so a
# randomForestSRC upgrade that grows a different forest from the same seed
# falls back to computing SHAP live instead of plotting values from another
# forest. The bundle also carries the RNG state after the live call, so every
# chunk after `shap-fit` sees the same stream either way.
#
# Run from the package root:
#   Rscript vignettes/precompute_regression.R

if (requireNamespace("ggRandomForests", quietly = TRUE)) {
  suppressMessages(library(ggRandomForests))
} else if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(export_all = FALSE, helpers = FALSE,
                    attach_testthat = FALSE)
} else {
  stop("Install ggRandomForests (or pkgload for dev builds) to run this script.")
}

for (pkg in c("MASS", "randomForestSRC", "kernelshap")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install '", pkg, "' to run this script.", call. = FALSE)
  }
}

# Same settings, data and calls as the vignette's setup, data-load, rfsrc-fit
# and shap-fit chunks.
old_opts <- options(mc.cores = 1, rf.cores = 1)
data(Boston, package = "MASS")
Boston$chas <- as.logical(Boston$chas) # nolint: object_name_linter

set.seed(42)
rfsrc_Boston <- randomForestSRC::rfsrc(medv ~ ., data = Boston, # nolint: object_name_linter
                                       ntree = 100, importance = "permute",
                                       err.block = 5)

set.seed(42)
shap_sample <- Boston[sample(nrow(Boston), 25), setdiff(colnames(Boston), "medv")]
gg_shp <- gg_shap(rfsrc_Boston, newdata = shap_sample, bg_n = 30)

saveRDS(
  list(oob = rfsrc_Boston$predicted.oob,
       shap_sample = shap_sample,
       gg_shp = gg_shp,
       seed = .Random.seed),
  file.path("vignettes", "regression_precomputed.rds"),
  compress = "xz"
)
options(old_opts)

message("wrote vignettes/regression_precomputed.rds")
