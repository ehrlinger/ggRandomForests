# ---- Dispatch --------------------------------------------------------------

test_that("gg_ivarpro: non-varpro input errors via the default method", {
  # No varPro fit needed — the default method fires before any varpro work.
  expect_error(gg_ivarpro(data.frame(a = 1:3)),
               "expected a 'varpro' object")
  expect_error(gg_ivarpro(1:3), "got an object of class integer")
})

# ---- Shape ----------------------------------------------------------------

test_that("gg_ivarpro regression returns long-format tidy frame", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  out <- gg_ivarpro(v, ivarpro_fit = iv)

  expect_s3_class(out, "gg_ivarpro")
  expect_s3_class(out, "data.frame")
  expect_setequal(names(out), c("obs", "variable", "local_imp", "selected"))
  expect_true(all(!is.na(out$local_imp)))  # NA cells filtered out
  expect_true(is.factor(out$variable))
})

test_that("gg_ivarpro classification adds class column", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  out <- gg_ivarpro(v, ivarpro_fit = iv)

  expect_s3_class(out, "gg_ivarpro")
  expect_true("class" %in% names(out))
  expect_setequal(as.character(unique(out$class)), levels(iris$Species))
})

test_that("gg_ivarpro variable factor levels ordered by descending mean(|local_imp|)", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_true(is.factor(out$variable))

  expected <- tapply(abs(out$local_imp), out$variable, mean, na.rm = TRUE)
  # Reversed-descending: most-important variable is the LAST level (top of
  # the plot after coord_flip).
  expected_order <- rev(names(sort(expected, decreasing = TRUE)))
  expect_equal(levels(out$variable), expected_order)
})

# ---- which_obs ------------------------------------------------------------

test_that("gg_ivarpro which_obs filters to a single observation", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  out <- gg_ivarpro(v, ivarpro_fit = iv, which_obs = 1L)
  expect_true(all(out$obs == 1L))
  expect_equal(attr(out, "provenance")$which_obs, 1L)
})

test_that("gg_ivarpro which_obs out of range errors with valid range", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  n  <- nrow(MASS::Boston)
  expect_error(
    gg_ivarpro(v, ivarpro_fit = iv, which_obs = n + 1L),
    "out of range"
  )
})

# ---- which_class ----------------------------------------------------------

test_that("gg_ivarpro binary classification which_class = NULL defaults to last factor level", {
  v  <- .varpro_iris_binary_for_ivarpro()
  iv <- .ivarpro_iris_binary()
  # Which cells ivarpro() leaves finite depends on the upstream RNG, so force
  # them finite: this test is about the default class, not varPro's output.
  iv[] <- lapply(iv, function(x) seq_along(x) / length(x))
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  prov <- attr(out, "provenance")
  expect_equal(prov$which_class, "virginica")
  expect_setequal(as.character(unique(out$class)), "virginica")
})

# Which cells ivarpro() leaves finite depends on the upstream RNG: on
# randomForestSRC 3.9.3 the binary fixture comes back all NA. The binary
# tests check ggRF's labelling and mirroring, not varPro's slopes, so they
# fill every cell with a finite value and keep varPro's attributes (target,
# ivarpro.path, data).
.finite_ivarpro <- function(iv) {
  iv[] <- lapply(seq_along(iv), function(j) (seq_len(nrow(iv)) + j) / nrow(iv) - 0.5)
  iv
}

# varPro explains the FIRST level on a binary fit (attr "target"); the last
# level is derived from it. Look up varPro's raw value for each output row.
.raw_ivarpro_at <- function(iv, out) {
  m <- as.matrix(iv)
  m[cbind(out$obs, match(as.character(out$variable), colnames(m)))]
}

test_that("gg_ivarpro binary: first level is varPro's own target profile", {
  v  <- .varpro_iris_binary_for_ivarpro()
  iv <- .ivarpro_iris_binary()
  iv <- .finite_ivarpro(iv)
  expect_equal(attr(iv, "target"), "versicolor")
  out <- gg_ivarpro(v, ivarpro_fit = iv, which_class = "versicolor")
  expect_gt(nrow(out), 0L)
  expect_equal(out$local_imp, .raw_ivarpro_at(iv, out))
})

test_that("gg_ivarpro binary: last level is the target's negated slopes", {
  v  <- .varpro_iris_binary_for_ivarpro()
  iv <- .ivarpro_iris_binary()
  iv <- .finite_ivarpro(iv)
  out <- gg_ivarpro(v, ivarpro_fit = iv)   # default: virginica
  expect_gt(nrow(out), 0L)
  expect_equal(out$local_imp, -.raw_ivarpro_at(iv, out))
})

test_that("gg_ivarpro binary: use.abs profiles are not negated", {
  v  <- .varpro_iris_binary_for_ivarpro()
  set.seed(20261005L)
  iv <- varPro::ivarpro(v, use.abs = TRUE)
  iv <- .finite_ivarpro(iv)
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_gt(nrow(out), 0L)
  expect_equal(out$local_imp, .raw_ivarpro_at(iv, out))
})

test_that("gg_ivarpro binary: a y.external target that is not a class is not mirrored", {
  v <- .varpro_iris_binary_for_ivarpro()
  p <- v$rf$predicted.oob
  set.seed(20261005L)
  iv <- varPro::ivarpro(v, y.external = matrix(p[, 2L], dimnames = list(NULL, "score")))
  iv <- .finite_ivarpro(iv)
  expect_equal(attr(iv, "target"), "score")
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_gt(nrow(out), 0L)
  expect_setequal(as.character(unique(out$class)), "virginica")
  expect_equal(out$local_imp, .raw_ivarpro_at(iv, out))
})

# A class whose every local-importance cell is nonfinite yields a 0-row
# frame; tagging it with its class name must not fail R's row-count check.
test_that("gg_ivarpro binary: all-nonfinite profile returns an empty gg_ivarpro", {
  v  <- .varpro_iris_binary_for_ivarpro()
  iv <- .ivarpro_iris_binary()
  iv[] <- lapply(iv, function(x) rep(NaN, length(x)))
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_s3_class(out, "gg_ivarpro")
  expect_equal(nrow(out), 0L)
  expect_true("class" %in% names(out))
})

test_that("gg_ivarpro multiclass: one all-nonfinite class drops out, the rest survive", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  iv[["setosa"]][] <- lapply(iv[["setosa"]], function(x) rep(NaN, length(x)))
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_gt(nrow(out), 0L)
  expect_false("setosa" %in% as.character(out$class))
})

# A y.external target may carry a class's name and still be any numeric
# response, so it must not be mirrored into a second, complementary class.
test_that("gg_ivarpro binary: y.external named after a class is not mirrored", {
  v <- .varpro_iris_binary_for_ivarpro()
  ext <- matrix(v$x[, 1L], dimnames = list(NULL, "versicolor"))
  ## A y.external profile is kept as one class, under its own target, so the
  ## other level has no rows and the default view is the profile's own level.
  ## precomputed with save.data = TRUE: the saved response is not the OOB
  ## probability of versicolor
  set.seed(20261023L)
  iv <- .finite_ivarpro(varPro::ivarpro(v, y.external = ext, save.data = TRUE))
  expect_equal(nrow(gg_ivarpro(v, ivarpro_fit = iv, which_class = "virginica")), 0L)
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_gt(nrow(out), 0L)
  expect_true(all(out$class == "versicolor"))
  expect_equal(out$local_imp, .raw_ivarpro_at(iv, out))
  ## precomputed, named after the second level: never what ivarpro() explains
  set.seed(20261023L)
  iv <- varPro::ivarpro(v, y.external = matrix(v$x[, 1L],
                                               dimnames = list(NULL, "virginica")),
                        save.data = FALSE)
  iv <- .finite_ivarpro(iv)
  expect_equal(nrow(gg_ivarpro(v, ivarpro_fit = iv, which_class = "versicolor")), 0L)
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_gt(nrow(out), 0L)
  expect_true(all(out$class == "virginica"))
  expect_equal(out$local_imp, .raw_ivarpro_at(iv, out))
  ## gg_ivarpro() runs ivarpro() itself, so it sees y.external in '...'. The
  ## mocked fit looks internal and saves no data, so only that check stops
  ## the mirror.
  iv_int <- .finite_ivarpro(.ivarpro_iris_binary())
  local_mocked_bindings(ivarpro = function(...) iv_int, .package = "varPro")
  expect_equal(nrow(gg_ivarpro(v, y.external = ext, which_class = "virginica")), 0L)
  out <- gg_ivarpro(v, y.external = ext)
  expect_gt(nrow(out), 0L)
  expect_true(all(out$class == "versicolor"))
  expect_equal(out$local_imp, .raw_ivarpro_at(iv_int, out))
})

test_that("gg_ivarpro binary: a saved internal target is still mirrored", {
  v <- .varpro_iris_binary_for_ivarpro()
  set.seed(20261023L)
  iv <- varPro::ivarpro(v, save.data = TRUE)
  iv <- .finite_ivarpro(iv)
  out <- gg_ivarpro(v, ivarpro_fit = iv, which_class = "versicolor")
  expect_gt(nrow(out), 0L)
  expect_equal(out$local_imp, .raw_ivarpro_at(iv, out))
  ## saved without its data: nothing refutes the internal target, so mirrored
  set.seed(20261023L)
  iv <- varPro::ivarpro(v, save.data = FALSE)
  expect_null(attr(iv, "data"))
  iv <- .finite_ivarpro(iv)
  out <- gg_ivarpro(v, ivarpro_fit = iv, which_class = "versicolor")
  expect_gt(nrow(out), 0L)
  expect_equal(out$local_imp, .raw_ivarpro_at(iv, out))
})

test_that("gg_ivarpro which_class explicit returns single class", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  out <- gg_ivarpro(v, ivarpro_fit = iv, which_class = "setosa")
  expect_equal(as.character(unique(out$class)), "setosa")
})

test_that("gg_ivarpro which_class not in levels errors", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  expect_error(
    gg_ivarpro(v, ivarpro_fit = iv, which_class = "bogus"),
    "is not a level of the response"
  )
})

test_that("gg_ivarpro which_class on regression warns and is ignored", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  expect_warning(
    out <- gg_ivarpro(v, ivarpro_fit = iv, which_class = "anything"),
    "ignored for regression family"
  )
  expect_false("class" %in% names(out))
})

# ---- cutoff polymorphism --------------------------------------------------

test_that("gg_ivarpro cutoff = NULL is per-class mean(|local_imp|) (named vector)", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  prov <- attr(out, "provenance")
  expect_named(prov$cutoff, levels(iris$Species))
  for (cls in levels(iris$Species)) {
    expect_equal(
      prov$cutoff[[cls]],
      mean(abs(out$local_imp[out$class == cls])),
      tolerance = 1e-10
    )
  }
})

test_that("gg_ivarpro scalar cutoff broadcasts across classes", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  out <- gg_ivarpro(v, ivarpro_fit = iv, cutoff = 0.5)
  prov <- attr(out, "provenance")
  expect_equal(unname(prov$cutoff), rep(0.5, 3))
})

test_that("gg_ivarpro regression cutoff is length-1 named numeric", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  prov <- attr(out, "provenance")
  expect_named(prov$cutoff, "regr")
  expect_length(prov$cutoff, 1L)
})

# ---- ivarpro_fit shape guard ----------------------------------------------

test_that("gg_ivarpro rejects malformed ivarpro_fit", {
  v <- .varpro_boston()
  expect_error(gg_ivarpro(v, ivarpro_fit = list()),
               "does not look like a varPro::ivarpro\\(\\) result")
})

test_that("gg_ivarpro classification ivarpro_fit must be list of K named frames", {
  v <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  iv_bad <- iv[c("setosa", "versicolor")]   # drop one class
  expect_error(
    gg_ivarpro(v, ivarpro_fit = iv_bad),
    "class"
  )
})

test_that("gg_ivarpro shape guard catches mismatched row counts (PR #99 Copilot)", {
  # Regression: rows mismatch
  v_regr  <- .varpro_boston()
  iv_regr <- .ivarpro_boston()
  iv_short <- iv_regr[seq_len(nrow(iv_regr) - 1L), , drop = FALSE]
  expect_error(
    gg_ivarpro(v_regr, ivarpro_fit = iv_short),
    "rows but object trained"
  )

  # Classification: per-class row count mismatch
  v_cls  <- .varpro_iris_multiclass_for_ivarpro()
  iv_cls <- .ivarpro_iris_multiclass()
  iv_cls_bad <- iv_cls
  iv_cls_bad$setosa <- iv_cls_bad$setosa[seq_len(nrow(iv_cls_bad$setosa) - 1L), ,
                                         drop = FALSE]
  expect_error(
    gg_ivarpro(v_cls, ivarpro_fit = iv_cls_bad),
    "rows but object trained"
  )

  # Classification: a per-class element is not a data.frame
  iv_cls_bad2 <- iv_cls
  iv_cls_bad2$setosa <- as.matrix(iv_cls_bad2$setosa)
  expect_error(
    gg_ivarpro(v_cls, ivarpro_fit = iv_cls_bad2),
    "is not a data.frame"
  )
})

# ---- ... + ivarpro_fit warning --------------------------------------------

test_that("gg_ivarpro warns when ... is supplied alongside ivarpro_fit", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  expect_warning(
    out <- gg_ivarpro(v, ivarpro_fit = iv, use.loo = TRUE),
    "ignored because ivarpro_fit is supplied"
  )
  expect_s3_class(out, "gg_ivarpro")
})

# ---- family guard ---------------------------------------------------------

test_that("gg_ivarpro names its supported families in unsupported-family errors", {
  regr_plus <- structure(list(family = "regr+"), class = "varpro")

  expect_error(
    gg_ivarpro(regr_plus),
    "^gg_ivarpro supports varPro regression, classification and survival fits only; got family = 'regr\\+'\\.$"
  )
})

# ---- factor predictors ----------------------------------------------------

test_that("gg_ivarpro keeps every encoded level of a factor predictor", {
  skip_on_cran()
  skip_if_not_installed("varPro")
  set.seed(20261223L)
  n <- 300L
  d <- data.frame(g = factor(sample(c("a", "b", "c"), n, TRUE)),
                  s = factor(sample(c("F", "M"), n, TRUE)),
                  x = runif(n))
  d$y <- 3 * (d$g == "a") + 2 * (d$s == "M") + 2 * d$x + rnorm(n, sd = 0.3)
  d$cls <- factor(ifelse(d$y > stats::median(d$y), "hi", "lo"))

  # Every finite cell of ivarpro()'s matrix reaches the frame, so no encoded
  # column can go missing. (g has three levels; s has two and is not split.)
  v  <- varPro::varpro(y ~ ., d[, c("y", "g", "s", "x")], ntree = 50)
  iv <- varPro::ivarpro(v)
  gg <- gg_ivarpro(v, ivarpro_fit = iv)
  expect_true(all(c("ga", "s") %in% levels(gg$variable)))
  expect_equal(nrow(gg), sum(is.finite(as.matrix(iv))))
  expect_gt(mean(gg$local_imp[gg$variable == "ga"]), 0)

  vc  <- varPro::varpro(cls ~ ., d[, c("cls", "g", "s", "x")], ntree = 50)
  ivc <- varPro::ivarpro(vc)
  ggc <- gg_ivarpro(vc, ivarpro_fit = ivc)
  expect_true("ga" %in% levels(ggc$variable))
  expect_equal(nrow(ggc), sum(is.finite(as.matrix(ivc))))
})

# ---- survival -------------------------------------------------------------

test_that("gg_ivarpro survival carries ivarpro's signed mortality slopes", {
  skip_on_cran()
  v  <- .varpro_pbc()
  iv <- .ivarpro_pbc()
  gg <- gg_ivarpro(v, ivarpro_fit = iv)

  expect_s3_class(gg, "gg_ivarpro")
  expect_named(gg, c("obs", "variable", "local_imp", "selected"))
  prov <- attr(gg, "provenance")
  expect_identical(prov$family, "surv")
  expect_named(prov$cutoff, "surv")
  expect_true(prov$precomputed)

  # Every finite cell survives, unchanged and in place.
  expect_equal(nrow(gg), sum(is.finite(as.matrix(iv))))
  src <- mapply(function(i, j) iv[[j]][i], gg$obs, as.character(gg$variable))
  expect_equal(gg$local_imp, unname(src))

  # The prediction explained is OOB mortality, which rises with bilirubin.
  expect_equal(attr(iv, "data")$y, as.numeric(v$rf$predicted.oob))
  expect_gt(mean(gg$local_imp[gg$variable == "bili"]), 0)
})

test_that("gg_ivarpro survival runs ivarpro() itself and filters to one obs", {
  skip_on_cran()
  v   <- .varpro_pbc()
  set.seed(20260526L)
  gg  <- gg_ivarpro(v)
  expect_false(attr(gg, "provenance")$precomputed)
  set.seed(20260526L)
  one <- gg_ivarpro(v, which_obs = gg$obs[1L])
  expect_gt(nrow(one), 0L)
  expect_true(all(one$obs == gg$obs[1L]))
})

test_that("gg_ivarpro survival warns on which_class and rejects a list fit", {
  skip_on_cran()
  v  <- .varpro_pbc()
  iv <- .ivarpro_pbc()
  expect_warning(gg_ivarpro(v, ivarpro_fit = iv, which_class = "a"),
                 "ignored for survival family")
  expect_error(gg_ivarpro(v, ivarpro_fit = list(iv)), "regression or survival")
})

test_that("gg_ivarpro survival plots, prints and summarizes", {
  skip_on_cran()
  gg <- gg_ivarpro(.varpro_pbc(), ivarpro_fit = .ivarpro_pbc())
  expect_s3_class(ggplot2::ggplot_build(plot(gg)), "ggplot_built")
  expect_output(print(gg), "surv")
  expect_s3_class(summary(gg), "summary.gg_ivarpro")
})

# ---- plot dispatch matrix --------------------------------------------------

test_that("plot.gg_ivarpro regression distribution builds", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  p <- plot(gg_ivarpro(v, ivarpro_fit = iv))
  expect_s3_class(p, "ggplot")
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("plot.gg_ivarpro regression which_obs builds (single panel)", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  p <- plot(gg_ivarpro(v, ivarpro_fit = iv, which_obs = 1L))
  expect_s3_class(p, "ggplot")
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("plot.gg_ivarpro classification distribution builds (faceted)", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  p <- plot(gg_ivarpro(v, ivarpro_fit = iv))
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  expect_true(length(unique(built$layout$layout$PANEL)) >= 2L)
})

test_that("plot.gg_ivarpro classification which_obs builds (faceted)", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  p <- plot(gg_ivarpro(v, ivarpro_fit = iv, which_obs = 1L))
  expect_s3_class(p, "ggplot")
  expect_silent(ggplot2::ggplot_build(p))
})

# ---- print + summary ------------------------------------------------------

test_that("print.gg_ivarpro prints invisibly with header", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  pr <- withVisible(print(out))
  expect_false(pr$visible)
  expect_identical(pr$value, out)
})

test_that("summary.gg_ivarpro regression returns descending named numeric", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  s <- summary(out)
  expect_s3_class(s, "summary.gg_ivarpro")
  vals <- as.numeric(unclass(s))
  expect_equal(vals, sort(vals, decreasing = TRUE))
})

test_that("summary.gg_ivarpro classification returns per-class list", {
  v  <- .varpro_iris_multiclass_for_ivarpro()
  iv <- .ivarpro_iris_multiclass()
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  s <- summary(out)
  expect_s3_class(s, "summary.gg_ivarpro")
  expect_true(is.list(unclass(s)))
  expect_setequal(names(unclass(s)), levels(iris$Species))
})

test_that("autoplot.gg_ivarpro matches plot", {
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()
  out <- gg_ivarpro(v, ivarpro_fit = iv)
  # The aggregate (no which_obs) regression view uses geom_jitter, whose
  # Stat re-randomises on every ggplot_build(). Seed both builds so the
  # comparison is deterministic — the test is checking that autoplot
  # delegates to plot, not testing jitter stability.
  set.seed(1L)
  d1 <- ggplot2::ggplot_build(plot(out))$data
  set.seed(1L)
  d2 <- ggplot2::ggplot_build(ggplot2::autoplot(out))$data
  expect_equal(d1, d2)
})

# ---- slow: cache equivalence ----------------------------------------------

test_that("gg_ivarpro cached and uncached paths agree (slow)", {
  testthat::skip_on_cran()
  if (!identical(Sys.getenv("GG_IVARPRO_SLOW_TESTS", "false"), "true")) {
    skip("Slow test - set GG_IVARPRO_SLOW_TESTS=true to run")
  }
  v  <- .varpro_boston()
  iv <- .ivarpro_boston()

  set.seed(20260526L)
  uncached <- gg_ivarpro(v)
  cached   <- gg_ivarpro(v, ivarpro_fit = iv)

  strip <- function(df) {
    attr(df, "provenance") <- NULL
    df
  }
  expect_equal(strip(as.data.frame(uncached)),
               strip(as.data.frame(cached)),
               tolerance = 1e-6)
  expect_false(attr(uncached, "provenance")$precomputed)
  expect_true(attr(cached,   "provenance")$precomputed)
})

## ---- labels= on the variable axis (issue #239) -----------------------------

test_that("plot.gg_ivarpro labels the variable axis on the jitter path", {
  out <- gg_ivarpro(.varpro_boston(), ivarpro_fit = .ivarpro_boston())
  p <- plot(out, labels = c(rm = "Rooms per dwelling"))

  expect_true("Rooms per dwelling" %in% .varpro_axis_labels(p))
})

test_that("plot.gg_ivarpro labels the variable axis on the which_obs bar path", {
  # The two branches build different geoms, so both need covering.
  out <- gg_ivarpro(.varpro_boston(), ivarpro_fit = .ivarpro_boston(),
                    which_obs = 1L)
  p <- plot(out, labels = c(rm = "Rooms per dwelling"))

  expect_true("Rooms per dwelling" %in% .varpro_axis_labels(p))
})

test_that("plot.gg_ivarpro falls back to the raw name per variable", {
  out <- gg_ivarpro(.varpro_boston(), ivarpro_fit = .ivarpro_boston())
  axis <- .varpro_axis_labels(plot(out, labels = c(rm = "Rooms per dwelling")))

  expect_false("rm" %in% axis)
  expect_true("crim" %in% axis)
})

test_that("plot.gg_ivarpro labels every panel when faceted by class", {
  out <- gg_ivarpro(.varpro_iris_multiclass_for_ivarpro(),
                    ivarpro_fit = .ivarpro_iris_multiclass())
  built <- ggplot2::ggplot_build(plot(out, labels = c(Petal.Width = "Petal width")))

  per_panel <- vapply(built$layout$panel_params,
                      function(pp) "Petal width" %in% as.character(pp$y$get_labels()),
                      logical(1))
  expect_gt(length(per_panel), 1L)
  expect_true(all(per_panel))
})

test_that("plot.gg_ivarpro with labels = NULL keeps the raw names", {
  out <- gg_ivarpro(.varpro_boston(), ivarpro_fit = .ivarpro_boston())

  expect_true("rm" %in% .varpro_axis_labels(plot(out)))
})

test_that("plot.gg_ivarpro warns once when no label resolves", {
  out <- gg_ivarpro(.varpro_boston(), ivarpro_fit = .ivarpro_boston())

  expect_warning(plot(out, labels = c(rm = "")), "No variable labels")
})

test_that("plot.gg_ivarpro keeps raw names and order in the returned data", {
  out <- gg_ivarpro(.varpro_boston(), ivarpro_fit = .ivarpro_boston())
  p <- plot(out, labels = c(rm = "Rooms per dwelling"))

  expect_true("rm" %in% as.character(p$data$variable))
  expect_equal(levels(p$data$variable), levels(out$variable))
})

test_that("autoplot.gg_ivarpro forwards labels", {
  out <- gg_ivarpro(.varpro_boston(), ivarpro_fit = .ivarpro_boston())
  p <- ggplot2::autoplot(out, labels = c(rm = "Rooms per dwelling"))

  expect_true("Rooms per dwelling" %in% .varpro_axis_labels(p))
})
