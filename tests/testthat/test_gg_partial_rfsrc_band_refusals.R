# Settings a subsample refit cannot carry are refused before any refit, not
# returned as an all-NA band.

test_that("band = TRUE stops up front for a bootstrap = \"by.user\" forest", {
  skip_if_not_installed("randomForestSRC")
  set.seed(31)
  airq <- na.omit(airquality)
  n    <- nrow(airq)
  samp <- matrix(rep(c(1L, 0L), length.out = n), nrow = n, ncol = 3L)
  rf   <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 3,
                                 bootstrap = "by.user", samp = samp)
  expect_error(
    gg_partial_rfsrc(rf, xvar.names = "Temp", band = TRUE, B = 3),
    "by.user"
  )
})

test_that("band_refit_refusal names a per-class sampsize", {
  fake <- list(n = 30L, forest = list(sampsize = c(5, 5, 5)))
  expect_match(band_refit_refusal(fake), "sampsize per class")
  fake$forest$sampsize <- function(x) c(x / 6, x / 6)
  expect_match(band_refit_refusal(fake), "sampsize per class")
  fake$forest$sampsize <- function(x) x * 0.5
  expect_null(band_refit_refusal(fake))
  expect_null(band_refit_refusal(list(n = 30L, forest = list())))
})
