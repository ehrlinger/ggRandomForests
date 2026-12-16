test_that("gg_partial_rfsrc imposes factor levels correctly (not collapsed)", {
  skip_if_not_installed("randomForestSRC")

  # A factor with a strong, monotone per-level effect. partial.rfsrc() imposes
  # a factor level by its integer code; passing the *labels* collapses every
  # level to one value (the bug this test guards). Ground truth: A < B < C.
  set.seed(101)
  n   <- 200
  grp <- factor(sample(c("A", "B", "C"), n, TRUE))
  y   <- c(A = 0, B = 5, C = 10)[as.character(grp)] + stats::rnorm(n, 0, 0.5)
  d   <- data.frame(y = y, grp = grp, noise = stats::rnorm(n))
  rf  <- randomForestSRC::rfsrc(y ~ ., data = d, ntree = 200)

  g     <- gg_partial_rfsrc(rf, xvar.names = "grp")
  means <- tapply(g$categorical$yhat, g$categorical$x, mean)

  # All three levels are present and labeled (not integer codes).
  expect_setequal(names(means), c("A", "B", "C"))

  # The levels must NOT collapse to a single value.
  expect_gt(diff(range(means)), 3)

  # The A < B < C ordering of the imposed effect is recovered.
  expect_lt(means[["A"]], means[["B"]])
  expect_lt(means[["B"]], means[["C"]])
})

test_that("gg_partial_rfsrc factor partial dependence matches ground truth", {
  skip_if_not_installed("randomForestSRC")

  set.seed(202)
  n   <- 200
  grp <- factor(sample(c("lo", "mid", "hi"), n, TRUE))
  y   <- c(lo = 1, mid = 4, hi = 7)[as.character(grp)] + stats::rnorm(n, 0, 0.4)
  d   <- data.frame(y = y, grp = grp, noise = stats::rnorm(n))
  rf  <- randomForestSRC::rfsrc(y ~ ., data = d, ntree = 300)

  lv    <- levels(grp)
  truth <- vapply(lv, function(lev) {
    dd <- d
    dd$grp <- factor(lev, levels = lv)
    mean(predict(rf, newdata = dd)$predicted)
  }, numeric(1))

  g     <- gg_partial_rfsrc(rf, xvar.names = "grp")
  means <- tapply(g$categorical$yhat, g$categorical$x, mean)[lv]

  # gg_partial_rfsrc should track the ground-truth partial dependence.
  expect_equal(as.numeric(means), as.numeric(truth), tolerance = 0.15)

  # x is returned as a factor in the model's level order (lo, mid, hi), not
  # alphabetical (hi, lo, mid), so downstream factor(x) does not re-sort it.
  expect_s3_class(g$categorical$x, "factor")
  expect_identical(levels(g$categorical$x), lv)
})

test_that("gg_partial_rfsrc rejects a non-rfsrc rf_model with a package error", {
  # Previously $xvar / $xvar.names were dereferenced before any class check,
  # so a bad model died with base R's "argument is of length zero".
  expect_error(
    gg_partial_rfsrc(list(), xvar.names = "x"),
    "expected an 'rfsrc' object"
  )
  expect_error(
    gg_partial_rfsrc(list(), xvar.names = "x"),
    "class list"
  )
  expect_error(gg_partial_rfsrc(NULL), "expected an 'rfsrc' object")
})

test_that("gg_partial_rfsrc averages over the training data, not newx", {
  # newx sets only the evaluation grid. Overwriting a non-target column must
  # leave yhat unchanged; holding that column fixed through xvar2.name must
  # move it. The regression vignette's surface once relied on the first and
  # drew a flat figure.
  set.seed(303)
  n <- 200
  d <- data.frame(x1 = runif(n), x2 = runif(n))
  d$y <- 5 * d$x1 + 10 * (d$x2 > 0.5) + rnorm(n, sd = 0.1)
  rf <- randomForestSRC::rfsrc(y ~ ., data = d, ntree = 50)

  # trim = 0: a newx grid is not trimmed, so the default grid must not be.
  base <- gg_partial_rfsrc(rf, xvar.names = "x1", n_eval = 5, trim = 0)

  newx <- rf$xvar
  newx$x2 <- 0.9
  ignored <- gg_partial_rfsrc(rf, xvar.names = "x1", newx = newx, n_eval = 5)
  expect_equal(ignored$continuous$yhat, base$continuous$yhat)

  newx$x2 <- rep_len(c(0.1, 0.9), nrow(newx))
  grouped <- gg_partial_rfsrc(rf, xvar.names = "x1", xvar2.name = "x2",
                              newx = newx, n_eval = 5)
  cont <- grouped$continuous
  expect_setequal(unique(cont$grp), c(0.1, 0.9))
  expect_gt(mean(cont$yhat[cont$grp == 0.9] - cont$yhat[cont$grp == 0.1]), 5)
})
