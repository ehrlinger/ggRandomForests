# Tests for gg_outpro(), the varPro::outpro() wrapper.
#
# outpro() grows no forest: it reads the varpro fit, and for the forest-based
# distances calls varpro.strength() on it. So nothing here reaches the
# formula-less rfsrc grow behind the gcc-UBSAN report (see
# helper-varpro-fixtures.R), and the tests run on CRAN.

.outpro_newcars <- function() {
  d <- mtcars[1:6, ]
  d[4:6, -1] <- d[4:6, -1] * 5
  d
}

test_that("gg_outpro: a wrong object errors", {
  expect_error(gg_outpro(1:3), "expected the list returned by varPro::outpro")
  expect_error(gg_outpro(mtcars), "class data.frame")
  expect_error(gg_outpro(.varpro_mtcars()), "class varpro")
  expect_error(gg_outpro(list(a = 1)), "with `distance`")
})

test_that("gg_outpro: a wrong null errors", {
  set.seed(42)
  op <- varPro::outpro(.varpro_mtcars())
  expect_error(gg_outpro(op, null = stats::ecdf(op$distance)), "varPro::outpro.null")
  expect_error(gg_outpro(op, null = list(cdf = identity)), "varPro::outpro.null")
  # outpro() itself has no cdf, so it is not a reference
  expect_error(gg_outpro(op, null = op), "varPro::outpro.null")
})

test_that("gg_outpro: a null computed with other settings errors", {
  set.seed(42)
  v  <- .varpro_mtcars()
  op <- varPro::outpro(v)
  expect_error(gg_outpro(op, null = varPro::outpro.null(v, reduce = FALSE)),
               "differ in variables, weights")
  expect_error(gg_outpro(op, null = varPro::outpro.null(v, neighbor = 10)),
               "differ in neighbor")
  expect_error(gg_outpro(op, null = varPro::outpro.null(v, distancef = "euclidean")),
               "distancef")
})

test_that("gg_outpro: in-sample result has one row per training case", {
  set.seed(42)
  op <- varPro::outpro(.varpro_mtcars())
  gg <- gg_outpro(op)
  expect_s3_class(gg, c("gg_outpro", "data.frame"), exact = TRUE)
  expect_named(gg, c("obs", "distance", "percentile"))
  expect_identical(gg$obs, seq_len(nrow(mtcars)))
  expect_identical(gg$distance, as.numeric(op$distance))
  expect_type(gg$percentile, "double")
  expect_true(all(is.na(gg$percentile)))

  prov <- attr(gg, "provenance")
  expect_identical(prov$source, "varPro::outpro")
  expect_identical(prov$n, nrow(mtcars))
  expect_false(prov$prediction)
  expect_identical(prov$distancef, "knn")
  expect_identical(prov$variables, op$selected.variables)
  expect_false(prov$has_null)
  expect_identical(prov$n_null, NA_integer_)
})

test_that("gg_outpro: newdata with a null gives the reference percentile", {
  set.seed(42)
  v   <- .varpro_mtcars()
  op  <- varPro::outpro(v, newdata = .outpro_newcars())
  ref <- varPro::outpro.null(v)
  gg  <- gg_outpro(op, null = ref)
  expect_equal(nrow(gg), 6L)
  expect_identical(gg$percentile, ref$cdf(as.numeric(op$distance)))
  # the shifted cars are further out than every training car
  expect_equal(gg$percentile[4:6], rep(1, 3))
  expect_true(min(gg$distance[4:6]) > max(gg$distance[1:3]))

  prov <- attr(gg, "provenance")
  expect_true(prov$prediction)
  expect_true(prov$has_null)
  expect_identical(prov$n_null, nrow(mtcars))
})

test_that("plot.gg_outpro: each panel builds and plots the right scale", {
  set.seed(42)
  v   <- .varpro_mtcars()
  op  <- varPro::outpro(v, newdata = .outpro_newcars())
  raw <- gg_outpro(op)
  pct <- gg_outpro(op, null = varPro::outpro.null(v))

  p <- plot(raw)
  expect_s3_class(p, "patchwork")
  expect_no_error(patchwork::patchworkGrob(p))
  expect_s3_class(autoplot(raw), "patchwork")
  expect_error(plot(raw, panel = "nope"))

  elbow <- plot(raw, panel = "elbow")
  expect_false(inherits(elbow, "patchwork"))
  expect_equal(ggplot2::layer_data(elbow)$y, sort(raw$distance))
  expect_match(elbow$labels$y, "Distance")

  elbow <- plot(pct, panel = "elbow")
  expect_equal(ggplot2::layer_data(elbow)$y, sort(pct$percentile))
  expect_match(elbow$labels$y, "Percentile")
  expect_equal(ggplot2::layer_scales(elbow)$y$get_limits(), c(0, 1))

  dens <- plot(pct, panel = "density")
  expect_false(inherits(dens, "patchwork"))
  expect_match(dens$labels$x, "Percentile")
  expect_no_error(ggplot2::ggplot_build(dens))
})

test_that("plot.gg_outpro: threshold is on the plotted scale", {
  set.seed(42)
  v   <- .varpro_mtcars()
  op  <- varPro::outpro(v, newdata = .outpro_newcars())
  raw <- gg_outpro(op)
  pct <- gg_outpro(op, null = varPro::outpro.null(v))

  expect_length(plot(raw, panel = "elbow")$layers, 1L)
  # a distance may exceed 1, a percentile may not
  p <- plot(raw, panel = "elbow", threshold = 1.5)
  expect_equal(ggplot2::layer_data(p, 2)$yintercept, 1.5)
  p <- plot(pct, panel = "density", threshold = 0.95)
  expect_equal(ggplot2::layer_data(p, 2)$xintercept, 0.95)
  expect_error(plot(pct, threshold = 1.5), "`threshold` must be")
  expect_error(plot(raw, threshold = -1), "`threshold` must be")
  expect_error(plot(raw, threshold = Inf), "`threshold` must be")
})

test_that("plot.gg_outpro: a method column colors by cohort", {
  set.seed(42)
  v   <- .varpro_mtcars()
  ref <- varPro::outpro.null(v)
  trn <- cbind(gg_outpro(varPro::outpro(v)), method = "train")
  new <- cbind(gg_outpro(varPro::outpro(v, newdata = .outpro_newcars()), null = ref),
               method = "new")
  gg  <- rbind(trn, new)
  class(gg) <- c("gg_outpro", "data.frame")

  p <- plot(gg, panel = "elbow")
  d <- ggplot2::layer_data(p)
  expect_length(unique(d$colour), 2L)
  # ranks run within each cohort
  expect_equal(max(d$x), nrow(mtcars))
  # some percentiles are missing, so both cohorts are drawn as distances
  expect_match(p$labels$y, "Distance")
  expect_length(unique(ggplot2::layer_data(plot(gg, panel = "density"))$fill), 2L)
})

test_that("print and summary report the reference and the variables", {
  set.seed(42)
  v   <- .varpro_mtcars()
  op  <- varPro::outpro(v, newdata = .outpro_newcars())
  raw <- gg_outpro(op)
  pct <- gg_outpro(op, null = varPro::outpro.null(v))

  txt <- utils::capture.output(out <- print(pct))
  expect_identical(out, pct)
  expect_length(txt, 1L)
  expect_match(txt, "gg_outpro.*n: 6.*reference n: 32")
  expect_no_match(utils::capture.output(print(raw)), "reference")

  s <- summary(pct)
  expect_s3_class(s, "summary.gg")
  expect_true(any(grepl(op$selected.variables[1], s$body, fixed = TRUE)))
  above <- sum(pct$percentile > 0.95)
  expect_true(any(grepl(sprintf("percentile: %d of 6", above), s$body)))
  expect_false(any(grepl("percentile", summary(raw)$body)))
})
