# End-point trimming, the rug of observed values, and the subsample
# confidence band of gg_partial_rfsrc().

airq_forest <- function() {
  airq <- na.omit(airquality)
  randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 20)
}

test_that("the default grid spans the 5th to 95th percentile", {
  skip_if_not_installed("randomForestSRC")
  set.seed(11)
  rf   <- airq_forest()
  temp <- rf$xvar$Temp
  lim  <- stats::quantile(temp, c(0.05, 0.95), type = 2, names = FALSE)

  pd <- gg_partial_rfsrc(rf, xvar.names = "Temp", n_eval = 10)
  x  <- pd$continuous$x
  expect_length(x, 10)
  expect_equal(range(x), lim)
  expect_gt(min(x), min(temp))
  expect_lt(max(x), max(temp))
})

test_that("trim = 0 keeps the full observed range", {
  skip_if_not_installed("randomForestSRC")
  set.seed(12)
  rf <- airq_forest()
  pd <- gg_partial_rfsrc(rf, xvar.names = "Temp", n_eval = 10, trim = 0)
  expect_equal(range(pd$continuous$x), range(rf$xvar$Temp))
})

test_that("trim leaves categorical predictors alone", {
  skip_if_not_installed("randomForestSRC")
  set.seed(13)
  rf <- airq_forest()
  pd <- gg_partial_rfsrc(rf, xvar.names = "Month")
  expect_setequal(as.character(unique(pd$categorical$x)),
                  as.character(sort(unique(rf$xvar$Month))))
})

test_that("trim is validated", {
  skip_if_not_installed("randomForestSRC")
  set.seed(14)
  rf <- airq_forest()
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", trim = 0.5), "trim")
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", trim = -0.1), "trim")
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", trim = c(0, 0.1)),
               "trim")
})

test_that("the observed attribute holds the training values for the rug", {
  skip_if_not_installed("randomForestSRC")
  set.seed(15)
  rf  <- airq_forest()
  pd  <- gg_partial_rfsrc(rf, xvar.names = c("Temp", "Wind", "Month"))
  obs <- attr(pd, "observed")
  expect_setequal(unique(obs$name), c("Temp", "Wind"))
  expect_equal(sort(obs$x[obs$name == "Wind"]), sort(rf$xvar$Wind))

  geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1L], "")
  pc <- gg_partial_rfsrc(rf, xvar.names = "Temp")
  expect_true("GeomRug" %in% geoms(plot(pc)))
  expect_false("GeomRug" %in% geoms(plot(pc, rug = FALSE)))
  expect_false("GeomRibbon" %in% geoms(plot(pc)))
})

test_that("band arguments are validated before any forest is grown", {
  skip_if_not_installed("randomForestSRC")
  set.seed(16)
  rf <- airq_forest()
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", band = NA), "band")
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", band = TRUE,
                                subratio = 0.8), "subratio")
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", band = TRUE, B = 1),
               "B")
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", xvar2.name = "Month",
                                band = TRUE), "xvar2.name")
})

test_that("band_subratio follows the subsample() default", {
  expect_equal(band_subratio(500, NULL), exp(-1))
  expect_equal(band_subratio(4000, NULL), exp(-1) * sqrt(1000 / 4000))
  expect_equal(band_subratio(500, 0.25), 0.25)
})

test_that("band_shares splits b in proportion and sums to b", {
  expect_equal(band_shares(c(70, 30), 37), c(26L, 11L))
  expect_equal(sum(band_shares(c(13, 29, 58), 41)), 41L)
})

test_that("band_rows draws without replacement within event status", {
  skip_if_not_installed("randomForestSRC")
  set.seed(17)
  data(veteran, package = "randomForestSRC")
  rf <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
                               ntree = 10)
  rows <- band_rows(rf, B = 4, subratio = exp(-1))
  b    <- as.integer(round(exp(-1) * rf$n))
  expect_true(all(lengths(rows) == b))
  expect_false(any(vapply(rows, anyDuplicated, 0L) > 0L))
  event <- rf$yvar$status > 0
  share <- band_shares(c(sum(!event), sum(event)), b)
  expect_true(all(vapply(rows, function(r) sum(event[r]), 0L) == share[2L]))
})

test_that("a regression band brackets the curve and is reproducible", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(18)
  rf <- airq_forest()
  set.seed(19)
  pd <- gg_partial_rfsrc(rf, xvar.names = c("Temp", "Wind"), n_eval = 6,
                         band = TRUE, B = 5)
  cont <- pd$continuous
  expect_true(all(c("se", "lower", "upper") %in% names(cont)))
  expect_true(all(is.finite(cont$se)))
  expect_true(all(cont$se > 0))
  expect_true(all(cont$lower <= cont$yhat & cont$yhat <= cont$upper))
  expect_equal(cont$upper - cont$yhat, stats::qnorm(0.975) * cont$se)
  expect_equal(attr(pd, "band")$B, 5L)

  set.seed(19)
  again <- gg_partial_rfsrc(rf, xvar.names = c("Temp", "Wind"), n_eval = 6,
                            band = TRUE, B = 5)
  expect_equal(again$continuous$se, cont$se)

  geoms <- vapply(plot(pd)$layers, function(l) class(l$geom)[1L], "")
  expect_true("GeomRibbon" %in% geoms)
})

test_that("a survival band has one value per grid point per horizon", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(20)
  data(veteran, package = "randomForestSRC")
  rf <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
                               ntree = 20)
  ti <- rf$time.interest
  pt <- c(ti[which.min(abs(ti - 30))], ti[which.min(abs(ti - 90))])
  pd <- gg_partial_rfsrc(rf, xvar.names = "age", partial.time = pt,
                         n_eval = 5, band = TRUE, B = 4)
  cont <- pd$continuous
  expect_equal(nrow(cont), 10L)
  expect_true(all(is.finite(cont$se)))
  expect_true(all(cont$lower <= cont$yhat & cont$yhat <= cont$upper))
  expect_s3_class(plot(pd), "ggplot")
})
