# Precompute the slow chunks of the regression vignette.
#
# Why this file exists: CRAN declined 4.1.0 at the incoming pretest for an
# overall check time just over ten minutes, with the vignette rebuild the
# largest step. The regression vignette now grows its forest on the 2,930
# Ames sales, and its subsample intervals, SHAP values, partial dependence
# bands, ALE curves, conditional curves and learning curve together cost
# minutes. Loading their results from disk removes that cost.
#
# The vignette still shows every call. It loads this bundle only when the
# bundle's OOB predictions match the forest it has just grown, so a
# randomForestSRC upgrade that grows a different forest from the same seed
# falls back to computing everything live instead of plotting results from
# another forest. Each slow chunk sets its own seed, so the two paths agree.
#
# The script does not copy the vignette's code. It runs the vignette's own
# chunks, in order, with the bundle switched off, and saves the objects those
# chunks made, so the two cannot drift apart.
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

for (pkg in c("modeldata", "randomForestSRC", "kernelshap")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install '", pkg, "' to run this script.", call. = FALSE)
  }
}

qmd <- file.path("vignettes", "ggRandomForests-regression.qmd")
out <- file.path("vignettes", "regression_precomputed.rds")
keep <- c("gg_vimp_ci", "md_ames", "gg_shp", "pd", "ale", "pd_surface", "lc")

# The R chunks of a .qmd, named by label, without their option lines.
# Every chunk must carry a label, and a unique one. Chunk options,
# eval included, are ignored: every chunk runs.
read_chunks <- function(path) {
  lines <- readLines(path)
  open <- grep("^```\\{r", lines)
  close <- grep("^```\\s*$", lines)
  chunks <- list()
  for (o in open) {
    e <- close[close > o][1]
    body <- if (e > o + 1) lines[(o + 1):(e - 1)] else character(0)
    label <- sub("^```\\{r[ ,]*([^, }]*).*$", "\\1", lines[o])
    opt <- grep("^#\\| label:", body, value = TRUE)
    if (length(opt)) label <- trimws(sub("^#\\| label:", "", opt[1]))
    chunks[[label]] <- body[!grepl("^#\\|", body)]
  }
  chunks
}

chunks <- read_chunks(qmd)
# Run from vignettes/, as R CMD check does, but with no bundle to load.
env <- new.env(parent = globalenv())
old_wd <- setwd(tempdir())
for (label in names(chunks)) {
  eval(parse(text = chunks[[label]]), envir = env)
  if (label == "use-precomputed") {
    env$use_pre <- FALSE
    env$pre_mismatch <- FALSE
  }
}
setwd(old_wd)

missing_obj <- setdiff(keep, ls(env))
if (length(missing_obj)) {
  stop("The vignette made no ", paste(missing_obj, collapse = ", "), ".")
}
# max.subtree() keeps a trees-by-depth node count matrix that the vignette
# never reads and that is most of its size, so drop it.
env$md_ames$nodes.at.depth <- NULL
# The version lets the vignette name it when it has to use a bundle
# made from another forest.
rfsrc_version <- as.character(packageVersion("randomForestSRC"))
saveRDS(c(list(oob = env$rfsrc_ames$predicted.oob,
               rfsrc_version = rfsrc_version),
          mget(keep, envir = env)),
        out, compress = "xz")
message("wrote ", out, " (", round(file.size(out) / 1024), " KB)")
