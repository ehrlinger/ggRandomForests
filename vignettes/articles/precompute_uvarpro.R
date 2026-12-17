# Precompute the dependency matrices in the unsupervised varPro article.
#
# Why this file exists: CRAN declined 4.1.0 at the incoming pretest for an
# overall check time just over ten minutes, with the vignette rebuild the
# largest step. The `beta_fit` chunk (varPro::get.beta.entropy()) and the
# `udep` chunk (gg_udependent(), which calls get.beta.entropy() again) are
# the two slow steps in this vignette. Loading both results from disk
# removes that cost.
#
# The vignette still shows both calls. It loads this bundle only when the
# bundle's uvarpro() rule table matches the fit it has just grown, so a
# varPro upgrade that grows a different forest from the same seed falls back
# to computing live. The bundle also carries the RNG state after each live
# call, so every later chunk sees the same stream either way.
#
# Run from the package root:
#   Rscript vignettes/articles/precompute_uvarpro.R

if (requireNamespace("ggRandomForests", quietly = TRUE)) {
  suppressMessages(library(ggRandomForests))
} else if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(export_all = FALSE, helpers = FALSE,
                    attach_testthat = FALSE)
} else {
  stop("Install ggRandomForests (or pkgload for dev builds) to run this script.")
}

# Same settings and calls as the vignette's setup, fit, beta_fit and udep
# chunks.
old_opts <- options(mc.cores = 1, rf.cores = 1)

set.seed(1)
u <- varPro::uvarpro(mtcars, ntree = 50)

beta_fit <- varPro::get.beta.entropy(u)
seed_beta <- .Random.seed

udep <- gg_udependent(u)
seed_udep <- .Random.seed

saveRDS(
  list(results = u$results,
       beta_fit = beta_fit, seed_beta = seed_beta,
       udep = udep, seed_udep = seed_udep),
  file.path("vignettes", "articles", "uvarpro_precomputed.rds"),
  compress = "xz"
)
options(old_opts)

message("wrote vignettes/articles/uvarpro_precomputed.rds")
