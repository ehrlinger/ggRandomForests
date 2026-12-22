# Tests for gg_outpro(), the varPro::outpro() wrapper.
#
# outpro() grows no forest: it reads the varpro fit, and for the forest-based
# distances calls varpro.strength() on it. So nothing here reaches the
# formula-less rfsrc grow behind the gcc-UBSAN report (see
# helper-varpro-fixtures.R).
#
# CRAN check time is the constraint. On CRAN these tests read the hand-built
# lists below, which cost nothing; every test that fits a forest, calls varPro
# or builds a plot has skip_on_cran(). The first real-varPro test checks the
# hand-built lists against what outpro() and outpro.null() return.

# The fields gg_outpro() reads from an outpro() list.
.mock_outpro <- function(distance = ((1:32) / 32)^2, oob.bits = 0) {
  list(
    distance           = distance,
    distance.args      = list(distancef = "knn", weights.used = c(0.8, 0.2)),
    neighbor           = 3,
    oob.bits           = oob.bits,
    selected.variables = c("disp", "cyl"),
    means              = c(disp = 230, cyl = 6),
    sds                = c(disp = 124, cyl = 2)
  )
}

# Six new cases, the last three further out than every reference case.
.mock_outpro_new <- function() {
  .mock_outpro(c(0.05, 0.2, 0.4, 2, 3, 4), oob.bits = 1)
}

.mock_outpro_null <- function() {
  ref <- .mock_outpro()
  ref$cdf <- stats::ecdf(ref$distance)
  ref
}

.outpro_newcars <- function() {
  d <- mtcars[1:6, ]
  d[4:6, -1] <- d[4:6, -1] * 5
  d
}

test_that("gg_outpro: a wrong object errors", {
  expect_error(gg_outpro(1:3), "expected the list returned by varPro::outpro")
  expect_error(gg_outpro(mtcars), "class data.frame")
  expect_error(gg_outpro(structure(list(), class = "varpro")), "class varpro")
  expect_error(gg_outpro(list(a = 1)), "with `distance`")
})

test_that("gg_outpro: a wrong null errors", {
  op <- .mock_outpro()
  expect_error(gg_outpro(op, null = stats::ecdf(op$distance)), "varPro::outpro.null")
  expect_error(gg_outpro(op, null = list(cdf = identity)), "varPro::outpro.null")
  # outpro() itself has no cdf, so it is not a reference
  expect_error(gg_outpro(op, null = op), "varPro::outpro.null")
})

test_that("gg_outpro: every setting is compared with the null", {
  op    <- .mock_outpro()
  other <- function(field, value) {
    ref <- .mock_outpro_null()
    ref[[field]] <- value
    ref
  }
  expect_no_error(gg_outpro(op, null = .mock_outpro_null()))
  expect_error(gg_outpro(op, null = other("selected.variables", c("disp", "wt"))),
               "differ in variables\\.")
  expect_error(gg_outpro(op, null = other(c("distance.args", "weights.used"), c(0.5, 0.5))),
               "differ in weights\\.")
  expect_error(gg_outpro(op, null = other("means", c(disp = 1, cyl = 1))),
               "differ in training means\\.")
  expect_error(gg_outpro(op, null = other("sds", c(disp = 1, cyl = 1))),
               "differ in training sds\\.")
  expect_error(gg_outpro(op, null = other("neighbor", 10)),
               "differ in neighbor\\.")
  expect_error(gg_outpro(op, null = other(c("distance.args", "distancef"), "euclidean")),
               "differ in distancef\\.")
})

test_that("gg_outpro: a weights mismatch says to reseed, others do not", {
  op  <- .mock_outpro()
  ref <- .mock_outpro_null()
  ref$distance.args$weights.used <- c(0.8, 0.3)
  expect_error(gg_outpro(op, null = ref), "same value right before each call")
  ref <- .mock_outpro_null()
  ref$selected.variables <- c("disp", "wt")
  expect_error(gg_outpro(op, null = ref), "same value right before each call")

  ref <- .mock_outpro_null()
  ref$neighbor <- 10
  err <- expect_error(gg_outpro(op, null = ref), "differ in neighbor\\.")
  expect_no_match(conditionMessage(err), "set.seed", fixed = TRUE)
})

test_that("gg_outpro: columns, percentile and provenance", {
  op <- .mock_outpro()
  gg <- gg_outpro(op)
  expect_s3_class(gg, c("gg_outpro", "data.frame"), exact = TRUE)
  expect_named(gg, c("obs", "distance", "percentile"))
  expect_identical(gg$obs, 1:32)
  expect_identical(gg$distance, op$distance)
  expect_type(gg$percentile, "double")
  expect_true(all(is.na(gg$percentile)))
  prov <- attr(gg, "provenance")
  expect_identical(prov$source, "varPro::outpro")
  expect_identical(prov$n, 32L)
  expect_false(prov$prediction)
  expect_identical(prov$distancef, "knn")
  expect_identical(prov$variables, c("disp", "cyl"))
  expect_false(prov$has_null)
  expect_identical(prov$n_null, NA_integer_)

  gg <- gg_outpro(.mock_outpro_new(), null = .mock_outpro_null())
  # (k / 32)^2 is at most 0.05, 0.2 and 0.4 for k up to 7, 14 and 20
  expect_equal(gg$percentile, c(7, 14, 20, 32, 32, 32) / 32)
  prov <- attr(gg, "provenance")
  expect_true(prov$prediction)
  expect_true(prov$has_null)
  expect_identical(prov$n_null, 32L)
})

test_that("gg_outpro: varPro returns the lists the tests above are built on", {
  skip_on_cran()
  set.seed(42)
  v     <- .varpro_mtcars()
  shape <- function(x, like) {
    lapply(x[names(like)], function(e) if (is.list(e)) "list" else mode(e))
  }
  expect_error(gg_outpro(v), "class varpro")
  op <- varPro::outpro(v)
  expect_identical(shape(op, .mock_outpro()), shape(.mock_outpro(), .mock_outpro()))
  args <- .mock_outpro()$distance.args
  expect_identical(shape(op$distance.args, args), shape(args, args))
  ref <- varPro::outpro.null(v)
  expect_identical(shape(ref, .mock_outpro_null()),
                   shape(.mock_outpro_null(), .mock_outpro_null()))

  expect_error(gg_outpro(op, null = stats::ecdf(op$distance)), "varPro::outpro.null")
  expect_error(gg_outpro(op, null = op), "varPro::outpro.null")
  gg <- gg_outpro(varPro::outpro(v, newdata = .outpro_newcars()), null = ref)
  expect_no_error(patchwork::patchworkGrob(plot(gg, threshold = 0.95)))
  expect_match(utils::capture.output(print(gg)), "gg_outpro.*n: 6.*reference n: 32")
  expect_true(any(grepl(op$selected.variables[1], summary(gg)$body, fixed = TRUE)))
})

test_that("gg_outpro: a null computed with other settings errors", {
  skip_on_cran()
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

test_that("gg_outpro: with over 150 trees the two calls need the same seed", {
  skip_on_cran()
  # varPro weighs the variables from a random 150 of these 200 trees.
  set.seed(42)
  v <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 200)
  set.seed(1)
  op <- varPro::outpro(v, newdata = .outpro_newcars())
  set.seed(1)
  ref <- varPro::outpro.null(v)
  expect_false(anyNA(gg_outpro(op, null = ref)$percentile))

  set.seed(2)
  ref <- varPro::outpro.null(v)
  expect_error(gg_outpro(op, null = ref), "same value right before each call")
})

test_that("gg_outpro: in-sample result has one row per training case", {
  skip_on_cran()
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
  skip_on_cran()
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
  skip_on_cran()
  op  <- .mock_outpro_new()
  raw <- gg_outpro(op)
  pct <- gg_outpro(op, null = .mock_outpro_null())

  expect_s3_class(plot(raw), "patchwork")
  expect_s3_class(autoplot(raw), "patchwork")
  expect_error(plot(raw, panel = "nope"))

  elbow <- plot(raw, panel = "elbow")
  expect_false(inherits(elbow, "patchwork"))
  expect_equal(elbow$data$score, raw$distance)
  expect_match(elbow$labels$y, "Distance")

  elbow <- plot(pct, panel = "elbow")
  expect_equal(elbow$data$score, pct$percentile)
  expect_match(elbow$labels$y, "Percentile")

  dens <- plot(pct, panel = "density")
  expect_false(inherits(dens, "patchwork"))
  expect_match(dens$labels$x, "Percentile")
})

test_that("plot.gg_outpro: the panels render", {
  skip_on_cran()
  op  <- .mock_outpro_new()
  raw <- gg_outpro(op)
  pct <- gg_outpro(op, null = .mock_outpro_null())

  expect_no_error(patchwork::patchworkGrob(plot(raw)))
  elbow <- plot(raw, panel = "elbow")
  expect_equal(ggplot2::layer_data(elbow)$y, sort(raw$distance))
  elbow <- plot(pct, panel = "elbow")
  expect_equal(ggplot2::layer_data(elbow)$y, sort(pct$percentile))
  expect_equal(ggplot2::layer_scales(elbow)$y$get_limits(), c(0, 1))
  expect_no_error(ggplot2::ggplot_build(plot(pct, panel = "density")))

  p <- plot(raw, panel = "elbow", threshold = 1.5)
  expect_equal(ggplot2::layer_data(p, 2)$yintercept, 1.5)
  p <- plot(pct, panel = "density", threshold = 0.95)
  expect_equal(ggplot2::layer_data(p, 2)$xintercept, 0.95)
})

test_that("plot.gg_outpro: threshold is on the plotted scale", {
  skip_on_cran()
  op  <- .mock_outpro_new()
  raw <- gg_outpro(op)
  pct <- gg_outpro(op, null = .mock_outpro_null())

  expect_length(plot(raw, panel = "elbow")$layers, 1L)
  # a distance may exceed 1, a percentile may not
  p <- plot(raw, panel = "elbow", threshold = 1.5)
  expect_equal(p$layers[[2]]$data$yintercept, 1.5)
  p <- plot(pct, panel = "density", threshold = 0.95)
  expect_equal(p$layers[[2]]$data$xintercept, 0.95)
  expect_error(plot(pct, threshold = 1.5), "`threshold` must be")
  expect_error(plot(raw, threshold = -1), "`threshold` must be")
  expect_error(plot(raw, threshold = Inf), "`threshold` must be")
})

test_that("plot.gg_outpro: a method column colors by cohort", {
  skip_on_cran()
  trn <- cbind(gg_outpro(.mock_outpro()), method = "train")
  new <- cbind(gg_outpro(.mock_outpro_new(), null = .mock_outpro_null()),
               method = "new")
  gg  <- rbind(trn, new)
  class(gg) <- c("gg_outpro", "data.frame")

  p <- plot(gg, panel = "elbow")
  d <- ggplot2::layer_data(p)
  expect_length(unique(d$colour), 2L)
  # ranks run within each cohort
  expect_equal(max(d$x), 32)
  # some percentiles are missing, so both cohorts are drawn as distances
  expect_match(p$labels$y, "Distance")
  expect_length(unique(ggplot2::layer_data(plot(gg, panel = "density"))$fill), 2L)

  # the idiom in ?plot.gg_outpro keeps the class, so plot() finds the method
  a <- gg_outpro(.mock_outpro())
  b <- gg_outpro(.mock_outpro_new(), null = .mock_outpro_null())
  a$method <- "train"
  b$method <- "new"
  ab <- rbind(a, b)
  expect_s3_class(ab, c("gg_outpro", "data.frame"), exact = TRUE)
  d <- plot(ab, panel = "elbow")$data
  cols <- c("score", "method", "rank")
  expect_equal(as.list(d[cols]), as.list(p$data[cols]))
})

test_that("print and summary report the reference and the variables", {
  op  <- .mock_outpro_new()
  raw <- gg_outpro(op)
  pct <- gg_outpro(op, null = .mock_outpro_null())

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

test_that("print and summary count the rows the object has now", {
  a <- gg_outpro(.mock_outpro())
  b <- gg_outpro(.mock_outpro_new(), null = .mock_outpro_null())

  # one object: the header is the one its provenance describes
  expect_identical(
    utils::capture.output(print(a)),
    "<gg_outpro>  from varPro::outpro  |  n: 32"
  )
  expect_identical(summary(a)$header, "<gg_outpro>  from varPro::outpro  |  n: 32")

  # rbind() and row subsetting carry the first object's provenance along
  ab  <- rbind(a, b)
  txt <- utils::capture.output(out <- print(ab))
  expect_match(txt, "n: 38$")
  expect_match(summary(ab)$header, "n: 38$")
  expect_identical(out, ab)
  expect_identical(attr(out, "provenance")$n, 32L)

  top <- b[b$distance > 1, ]
  expect_match(utils::capture.output(print(top)), "\\| +n: 3 +\\| +reference n: 32$")
  expect_match(summary(top)$header, "n: 3$")

  # no provenance, no n
  attr(a, "provenance") <- NULL
  expect_identical(utils::capture.output(print(a)), "<gg_outpro>")
  expect_identical(summary(a)$header, "<gg_outpro>")
})
