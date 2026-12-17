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

test_that("a grid supplied through newx is not trimmed", {
  skip_if_not_installed("randomForestSRC")
  set.seed(21)
  rf   <- airq_forest()
  newx <- rf$xvar[1:30, ]
  pd   <- gg_partial_rfsrc(rf, xvar.names = "Temp", newx = newx, n_eval = 5)
  expect_equal(range(pd$continuous$x), range(newx$Temp))
})

test_that("a variable that would trim to one value keeps its full range", {
  x <- c(rep(0, 95), 1:5)
  expect_equal(trim_support(x, 0.05), x)
  y <- seq_len(100)
  # Type 2 quantiles average the 5th and 6th values at the lower limit.
  expect_equal(range(trim_support(y, 0.05)), c(6, 95))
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
  # The rug stays inside the trimmed curve's range.
  p   <- plot(pc)
  rug <- p$layers[[which(geoms(p) == "GeomRug")]]$data
  expect_gte(min(rug$x), min(pc$continuous$x))
  expect_lte(max(rug$x), max(pc$continuous$x))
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
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", band = TRUE,
                                B = Inf), "B")
  expect_error(gg_partial_rfsrc(rf, xvar.names = "Temp", xvar2.name = "Month",
                                band = TRUE), "xvar2.name")
})

test_that("band = TRUE is refused for mortality", {
  skip_if_not_installed("randomForestSRC")
  set.seed(22)
  data(veteran, package = "randomForestSRC")
  rf <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
                               ntree = 10)
  expect_error(gg_partial_rfsrc(rf, xvar.names = "age", partial.type = "mort",
                                band = TRUE, B = 3), "mort")
})

test_that("band_se is the delete-d jackknife standard error", {
  hat  <- c(1, 2)
  star <- matrix(c(1.5, 2.0,
                   0.5, 3.0), nrow = 2)
  # point 1: deviations 0.5, -0.5; point 2: 0, 1
  expect_equal(band_se(hat, star, 0.25),
               sqrt(0.25 * c(0.25, 0.5)))
  star[1, 1] <- NA
  expect_equal(band_se(hat, star, 0.25)[1], sqrt(0.25 * 0.25))
  expect_true(is.na(band_se(1, matrix(NA_real_, 1, 2), 0.25)))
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

  # A subsample forest holds only the full forest's event times that fall in
  # its subsample, and each horizon is read at one of them, never later.
  fit <- band_refit(rf, rows[[1L]], seed = 1L)
  expect_true(all(fit$time.interest %in% rf$time.interest))
  pt  <- snap_partial_time(rf, c(30, 90, 180))
  h   <- refit_horizons(fit$time.interest, pt)
  expect_true(all(h$time[!h$early] <= pt[!h$early]))
  expect_true(all(h$time %in% fit$time.interest))
})

test_that("a horizon is read at the last event at or before it", {
  h <- refit_horizons(c(5, 10, 20), c(1, 10, 15, 25))
  expect_equal(h$early, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(h$time[!h$early], c(10, 10, 20))
})

test_that("before a refit's first event, survival is 1 and the CHF 0", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(27)
  data(veteran, package = "randomForestSRC")
  rf  <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
                                ntree = 10)
  fit <- band_refit(rf, band_rows(rf, B = 1, subratio = exp(-1))[[1L]], 1L)
  before <- min(fit$time.interest) / 2
  later  <- fit$time.interest[3L]
  pt     <- c(before, later)
  s_val <- refit_partial(fit, "age", rf$xvar, 10L, 4L, 0.05, TRUE, pt,
                         "surv", 8L)
  c_val <- refit_partial(fit, "age", rf$xvar, 10L, 4L, 0.05, TRUE, pt,
                         "chf", 8L)
  expect_equal(s_val[1:4], rep(1, 4))
  expect_equal(c_val[1:4], rep(0, 4))
  expect_true(all(s_val[5:8] < 1))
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

test_that("a classification band covers the first class's probability", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(23)
  rf <- randomForestSRC::rfsrc(Species ~ ., data = iris, ntree = 20)
  rows <- band_rows(rf, B = 3, subratio = exp(-1))
  per_class <- vapply(rows, function(r) as.vector(table(rf$yvar[r])), integer(3))
  expect_true(all(per_class == band_shares(as.vector(table(rf$yvar)),
                                           length(rows[[1L]]))))
  pd <- gg_partial_rfsrc(rf, xvar.names = "Petal.Length", n_eval = 5,
                         band = TRUE, B = 3)
  cont <- pd$continuous
  expect_true(all(is.finite(cont$se)))
  expect_true(all(cont$lower <= cont$yhat & cont$yhat <= cont$upper))
})

test_that("a band is drawn for a forest grown with na.impute", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(24)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airquality, ntree = 20,
                               na.action = "na.impute")
  pd <- gg_partial_rfsrc(rf, xvar.names = "Wind", n_eval = 5,
                         band = TRUE, B = 3)
  expect_true(all(is.finite(pd$continuous$se)))
})

test_that("failed subsample refits are dropped with one warning each", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  local_edition(3)
  set.seed(25)
  rf <- airq_forest()

  # Every refit fails: no band, and the reason is given once.
  local_mocked_bindings(band_refit = function(...) stop("boom"))
  w <- character()
  pd <- withCallingHandlers(
    gg_partial_rfsrc(rf, xvar.names = c("Temp", "Wind"), n_eval = 4,
                     band = TRUE, B = 3),
    warning = function(cnd) {
      w <<- c(w, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    })
  expect_length(w, 2L)
  expect_true(all(grepl("none of the 3", w)))
  expect_equal(sum(grepl("boom", w)), 1L)
  expect_true(all(is.na(pd$continuous$se)))
})

test_that("a band rests on the refits that succeed", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  local_edition(3)
  set.seed(26)
  rf <- airq_forest()
  real <- band_refit
  calls <- 0L
  local_mocked_bindings(band_refit = function(...) {
    calls <<- calls + 1L
    if (calls == 1L) stop("first refit fails")
    real(...)
  })
  expect_warning(
    pd <- gg_partial_rfsrc(rf, xvar.names = "Temp", n_eval = 4,
                           band = TRUE, B = 3),
    "1 of 3 subsample forests"
  )
  expect_true(all(is.finite(pd$continuous$se)))
})

# The branches below are the ones the PR's own tests left unexercised: the
# refusals a band raises before growing anything, the strata a missing
# outcome adds, the settings a subsample refit carries over from the full
# forest, and the rug and ribbon layers when there is nothing to draw.

test_that("band = TRUE is refused for a family other than regr, class or surv", {
  expect_error(check_band_model(list(family = "unsupv"), NULL),
               "family is 'unsupv'")
  expect_error(check_band_model(list(family = "regr+"), NULL),
               "family is 'regr\\+'")
  expect_null(check_band_model(list(family = "regr"), NULL))
  expect_null(check_band_model(list(family = "surv"), NULL,
                               partial.type = "chf"))
})

test_that("a missing outcome is a stratum of its own", {
  cls <- band_strata(list(family = "class",
                          yvar = factor(c("a", NA, "b", "a"))))
  expect_equal(levels(cls), c("a", "b", "(missing)"))
  expect_equal(as.character(cls), c("a", "(missing)", "b", "a"))

  srv <- band_strata(list(family = "surv", yvar.names = c("time", "status"),
                          yvar = data.frame(time = 1:4,
                                            status = c(1, 0, NA, 2))))
  expect_equal(levels(srv), c("FALSE", "TRUE", "(missing)"))
  expect_equal(as.character(srv), c("TRUE", "FALSE", "(missing)", "TRUE"))

  # Without a missing status there is no third level.
  srv2 <- band_strata(list(family = "surv", yvar.names = c("time", "status"),
                           yvar = data.frame(time = 1:3, status = c(1, 0, 1))))
  expect_equal(levels(srv2), c("FALSE", "TRUE"))
  expect_null(band_strata(list(family = "regr", yvar = c(1, NA, 3))))
})

test_that("band_rows refuses a subsample with no event or no smallest class", {
  set.seed(32)
  # 19 censored and 1 event: a subsample of 2 takes both rows from the
  # censored stratum by the largest remainder, and so holds no event.
  srv <- list(family = "surv", n = 20L, yvar.names = c("time", "status"),
              yvar = data.frame(time = 1:20, status = c(rep(0, 19), 1)))
  expect_error(band_rows(srv, B = 2, subratio = 0.1), "holds no event")

  # 19 of one class and 1 of another: the smaller class gets no row.
  cls <- list(family = "class", n = 20L,
              yvar = factor(c(rep("a", 19), "b")))
  expect_error(band_rows(cls, B = 2, subratio = 0.1), "smallest class")
})

test_that("rows with a missing outcome are drawn in proportion", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(33)
  iris_na <- iris
  iris_na$Species[c(1, 60, 120)] <- NA
  rf_cls <- randomForestSRC::rfsrc(Species ~ ., data = iris_na, ntree = 5,
                                   na.action = "na.impute")
  str_cls <- band_strata(rf_cls)
  expect_equal(sum(str_cls == "(missing)"), 3L)
  rows  <- band_rows(rf_cls, B = 3, subratio = exp(-1))
  share <- band_shares(as.vector(table(str_cls)), length(rows[[1L]]))
  expect_true(all(vapply(rows, function(r) sum(str_cls[r] == "(missing)"), 0L) ==
                    share[4L]))

  data(veteran, package = "randomForestSRC")
  vet_na <- veteran
  vet_na$status[c(3, 8, 15)] <- NA
  rf_srv <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = vet_na,
                                   ntree = 5, na.action = "na.impute")
  str_srv <- band_strata(rf_srv)
  expect_equal(levels(str_srv), c("FALSE", "TRUE", "(missing)"))
  rows  <- band_rows(rf_srv, B = 3, subratio = exp(-1))
  share <- band_shares(as.vector(table(str_srv)), length(rows[[1L]]))
  expect_true(all(vapply(rows, function(r) sum(str_srv[r] == "(missing)"), 0L) ==
                    share[3L]))
})

test_that("a subsample refit carries the full forest's settings", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(34)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 5,
                               nodedepth = 3,
                               xvar.wt = c(1, 2, 1, 1, 1),
                               split.wt = c(1, 1, 2, 1, 1),
                               case.wt = seq_len(nrow(airq)),
                               sampsize = 60)
  rows <- band_rows(rf, B = 1, subratio = 0.4)[[1L]]
  fit  <- band_refit(rf, rows, seed = 1L)

  expect_equal(fit$n, length(rows))
  expect_equal(fit$ntree, rf$ntree)
  expect_equal(fit$nodedepth, 3)
  expect_equal(fit$xvar.wt, rf$xvar.wt)
  expect_equal(fit$split.wt, rf$split.wt)
  expect_equal(fit$forest$case.wt, rf$forest$case.wt[rows])
  expect_equal(fit$forest$bootstrap, rf$forest$bootstrap)
  expect_equal(fit$forest$samptype, rf$forest$samptype)
  # sampsize is the same share of the subsample as of the full data.
  expect_equal(round(fit$forest$sampsize(fit$n)),
               round(60 * length(rows) / rf$n))
})

test_that("a sampsize stored as a number is rescaled; one per class is refused", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(35)
  # randomForestSRC 3.10 stores sampsize as a function. The numeric and
  # per-class branches are reached here by setting the stored value by hand.
  rf   <- airq_forest()
  rows <- band_rows(rf, B = 1, subratio = 0.4)[[1L]]

  rf$forest$sampsize <- 50
  fit <- band_refit(rf, rows, seed = 1L)
  expect_equal(round(fit$forest$sampsize(fit$n)),
               round(50 * length(rows) / rf$n))

  rf$forest$sampsize <- c(20, 20)
  expect_error(band_refit(rf, rows, seed = 1L), "sampsize per class")
})

test_that("bootstrap = by.user is refused for a subsample refit", {
  skip_if_not_installed("randomForestSRC")
  set.seed(36)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 3,
                               bootstrap = "by.user",
                               samp = matrix(1L, nrow(airq), 3))
  expect_error(band_refit(rf, 1:40, seed = 1L), "by.user")
})

test_that("a forest with no stored na.action refits under the one it used", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(37)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airquality, ntree = 5,
                               na.action = "na.impute")
  rows <- band_rows(rf, B = 1, subratio = 0.4)[[1L]]
  rf$forest$na.action <- NULL
  expect_equal(band_refit(rf, rows, seed = 1L)$forest$na.action, "na.impute")

  rf_omit <- airq_forest()
  rows <- band_rows(rf_omit, B = 1, subratio = 0.4)[[1L]]
  rf_omit$forest$na.action <- NULL
  expect_equal(band_refit(rf_omit, rows, seed = 1L)$forest$na.action,
               "na.omit")
})

test_that("refit_partial gives NULL for a refit it cannot read", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  set.seed(38)
  rf  <- airq_forest()
  fit <- band_refit(rf, band_rows(rf, B = 1, subratio = 0.4)[[1L]], 1L)
  # A grid column the forest was not grown on: partial.rfsrc() stops, and the
  # refit is dropped rather than the error raised.
  newx      <- rf$xvar
  newx$junk <- seq_len(nrow(newx))
  expect_null(refit_partial(fit, "junk", newx, 10L, 4L, 0.05,
                            FALSE, NULL, NULL, 4L))
  expect_length(refit_partial(fit, "Temp", newx, 10L, 4L, 0.05,
                              FALSE, NULL, NULL, 4L), 4L)

  # A survival refit whose grid does not match the full forest's row count.
  data(veteran, package = "randomForestSRC")
  rf_srv  <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
                                    ntree = 10)
  fit_srv <- band_refit(rf_srv, band_rows(rf_srv, B = 1,
                                          subratio = exp(-1))[[1L]], 1L)
  pt <- fit_srv$time.interest[c(3L, 5L)]
  expect_length(refit_partial(fit_srv, "age", rf_srv$xvar, 10L, 4L, 0.05,
                              TRUE, pt, "surv", 8L), 8L)
  expect_null(refit_partial(fit_srv, "age", rf_srv$xvar, 10L, 4L, 0.05,
                            TRUE, pt, "surv", 10L))
})

test_that("the rug and ribbon layers are left out when there is nothing to draw", {
  cont <- data.frame(name = "Temp", x = c(60, 75, 90), yhat = c(1, 2, 3))
  expect_null(partial_rug_layer(NULL, cont))
  expect_null(partial_rug_layer(data.frame(name = character(), x = numeric()),
                                cont))
  # Every training value outside the curve's range.
  expect_null(partial_rug_layer(data.frame(name = "Temp", x = c(10, 200)),
                                cont))
  # A value for a variable with no curve is not drawn either.
  expect_null(partial_rug_layer(data.frame(name = "Wind", x = 75), cont))
  rug <- partial_rug_layer(data.frame(name = "Temp", x = c(10, 70, 200)), cont)
  expect_s3_class(rug, "LayerInstance")
  expect_equal(rug$data$x, 70)

  expect_null(partial_band_layer(cont, by_time = FALSE))

  skip_if_not_installed("randomForestSRC")
  set.seed(39)
  pc <- gg_partial_rfsrc(airq_forest(), xvar.names = "Temp", n_eval = 5)
  attr(pc, "observed") <- NULL
  geoms <- vapply(plot(pc)$layers, function(l) class(l$geom)[1L], "")
  expect_false("GeomRug" %in% geoms)
})
