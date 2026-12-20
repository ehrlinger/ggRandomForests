# Tests for gg_partial and gg_partial_rfsrc

# Helper: create mock partial plot data (matching the structure returned by
# randomForestSRC::plot.variable())
make_mock_partial_data <- function() {
  set.seed(42)
  # Wind: continuous (15 unique values > cat_limit of 10)
  wind_x <- seq(1.7, 20.7, length.out = 15)
  # Month: categorical (5 unique values < cat_limit of 10)
  month_x <- rep(c(5, 6, 7, 8, 9), 3)

  list(
    plotthis = list(
      Wind = list(
        x = wind_x,
        yhat = rnorm(15, mean = 50, sd = 10)
      ),
      Month = list(
        x = month_x,
        yhat = rnorm(15, mean = 50, sd = 10)
      )
    )
  )
}

# ---- gg_partial unit tests -----------------------------------------------

test_that("gg_partial returns a gg_partial object with continuous and categorical", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta)

  expect_s3_class(result, "gg_partial")
  expect_named(result, c("continuous", "categorical"))
  expect_s3_class(result$continuous, "data.frame")
  expect_s3_class(result$categorical, "data.frame")
})

test_that("gg_partial correctly separates continuous and categorical", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta)

  # Wind has 15 unique values > cat_limit=10, so it is continuous
  expect_true("Wind" %in% result$continuous$name)
  expect_false("Wind" %in% result$categorical$name)

  # Month has 5 unique values <= cat_limit=10, so it is categorical
  expect_true("Month" %in% result$categorical$name)
  expect_false("Month" %in% result$continuous$name)
})

test_that("gg_partial continuous output has correct columns", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta)

  expect_true(all(c("x", "yhat", "name") %in% colnames(result$continuous)))
})

test_that("gg_partial categorical output has correct columns", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta)

  expect_true(all(c("x", "yhat", "name") %in% colnames(result$categorical)))
  # Categorical x should be a factor
  expect_s3_class(result$categorical$x, "factor")
})

test_that("gg_partial respects nvars argument", {
  mock_dta <- make_mock_partial_data()

  # nvars=1 processes only Wind (first variable, continuous)
  result <- gg_partial(mock_dta, nvars = 1)

  expect_true("Wind" %in% result$continuous$name)
  expect_equal(nrow(result$categorical), 0)
})

test_that("gg_partial adds model column when model argument is provided", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta, model = "my_model")

  expect_true("model" %in% colnames(result$continuous))
  expect_true("model" %in% colnames(result$categorical))
  expect_equal(unique(result$continuous$model), "my_model")
  expect_equal(unique(result$categorical$model), "my_model")
})

test_that("gg_partial without model argument has no model column", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta)

  expect_false("model" %in% colnames(result$continuous))
  expect_false("model" %in% colnames(result$categorical))
})

test_that("gg_partial with high cat_limit classifies Wind as categorical", {
  mock_dta <- make_mock_partial_data()
  # cat_limit=100 means all variables become categorical
  result <- gg_partial(mock_dta, cat_limit = 100)

  expect_equal(nrow(result$continuous), 0)
  expect_true("Wind" %in% result$categorical$name)
  expect_true("Month" %in% result$categorical$name)
})

test_that("gg_partial with low cat_limit classifies Month as continuous", {
  mock_dta <- make_mock_partial_data()
  # cat_limit=1 means Month (5 unique) is also continuous
  result <- gg_partial(mock_dta, cat_limit = 1)

  expect_true("Wind" %in% result$continuous$name)
  expect_true("Month" %in% result$continuous$name)
  expect_equal(nrow(result$categorical), 0)
})

# ---- gg_partial_rfsrc integration tests -----------------------------------

test_that("gg_partial_rfsrc regression returns a gg_partial_rfsrc object", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  result <- gg_partial_rfsrc(rf, xvar.names = c("Wind"))

  expect_s3_class(result, "gg_partial_rfsrc")
  expect_named(result, c("continuous", "categorical"))
  expect_s3_class(result$continuous, "data.frame")
  expect_s3_class(result$categorical, "data.frame")
})

test_that("plot.gg_partial returns a ggplot for continuous-only data", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta, nvars = 1)   # only Wind (continuous)

  gg_plt <- plot(result)
  expect_s3_class(gg_plt, "ggplot")
})

test_that("plot.gg_partial returns a single ggplot when both types present", {
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta)

  out <- plot(result)
  # patchwork combines the two panels into a single ggplot-inheriting object.
  expect_s3_class(out, "ggplot")
})

test_that("plot.gg_partial_rfsrc returns a ggplot", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)
  result <- gg_partial_rfsrc(rf, xvar.names = "Wind")

  gg_plt <- plot(result)
  expect_s3_class(gg_plt, "ggplot")
})

test_that("gg_partial_rfsrc Wind is continuous in airquality model", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  result <- gg_partial_rfsrc(rf, xvar.names = c("Wind"))

  # Wind has many unique values, should land in continuous
  expect_gt(nrow(result$continuous), 0)
  expect_true("Wind" %in% result$continuous$name)
})

test_that("gg_partial_rfsrc error on invalid xvar.names", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  expect_error(
    gg_partial_rfsrc(rf, xvar.names = c("NotAColumn")),
    "xvar.names contains column names not found"
  )
})

test_that("gg_partial_rfsrc error on invalid newx columns", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  bad_newx <- data.frame(foo = 1:10, bar = 1:10)
  expect_error(
    gg_partial_rfsrc(rf, xvar.names = c("Wind"), newx = bad_newx),
    "newx must be a dataframe"
  )
})

test_that("gg_partial_rfsrc uses supplied newx data", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  newx <- rf$xvar[1:20, ]
  result <- gg_partial_rfsrc(rf, xvar.names = c("Wind"), newx = newx)

  expect_type(result, "list")
  expect_named(result, c("continuous", "categorical"))
})

test_that("gg_partial_rfsrc works with multiple xvar.names", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  result <- gg_partial_rfsrc(rf, xvar.names = c("Wind", "Temp"))

  expect_gt(nrow(result$continuous), 0)
})

test_that("gg_partial_rfsrc with xvar2.name returns grouped result", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  result <- gg_partial_rfsrc(rf,
    xvar.names = c("Wind"),
    xvar2.name = "Month"
  )

  expect_type(result, "list")
  expect_named(result, c("continuous", "categorical"))
  # grouped output should have a grp column
  if (nrow(result$continuous) > 0) {
    expect_true("grp" %in% colnames(result$continuous))
  }
})

# ---- n_eval and cat_limit ---------------------------------------------------

test_that("n_eval limits evaluation grid size for continuous variables", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf   <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  # Wind has 31 unique values in the full airquality dataset; n_eval = 8
  # should produce at most 8 evaluation points in the output
  result <- gg_partial_rfsrc(rf, xvar.names = "Wind", n_eval = 8)

  expect_gt(nrow(result$continuous), 0)
  expect_lte(nrow(result$continuous), 8)
})

test_that("default n_eval = 25 caps large continuous grids", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf   <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  result <- gg_partial_rfsrc(rf, xvar.names = "Wind")  # default n_eval = 25

  expect_lte(nrow(result$continuous), 25)
})

test_that("cat_limit controls continuous vs categorical dispatch", {
  skip_if_not_installed("randomForestSRC")

  set.seed(42)
  airq <- na.omit(airquality)
  rf   <- randomForestSRC::rfsrc(Ozone ~ ., data = airq, ntree = 50, nsplit = 5)

  # Month has 5 unique values.
  # With default cat_limit = 10: Month → categorical
  result_cat <- gg_partial_rfsrc(rf, xvar.names = "Month", cat_limit = 10)
  expect_gt(nrow(result_cat$categorical), 0)
  expect_true("Month" %in% result_cat$categorical$name)

  # With cat_limit = 3: Month (5 unique values >= 3) → continuous
  result_cont <- gg_partial_rfsrc(rf, xvar.names = "Month", cat_limit = 3)
  expect_gt(nrow(result_cont$continuous), 0)
  expect_true("Month" %in% result_cont$continuous$name)
})

# ---- survival forest path ---------------------------------------------------

# Helper: fit a small survival forest on veteran data (n = 137, fast to build)
make_veteran_rf <- function() {
  skip_if_not_installed("randomForestSRC")
  skip_if_not_installed("survival")
  veteran <- survival::veteran        # direct access avoids .GlobalEnv loading issue
  Surv    <- survival::Surv           # parseFormula rejects namespace::Surv(...) syntax # nolint: object_name_linter
  set.seed(42)
  randomForestSRC::rfsrc(
    Surv(time, status) ~ trt + karno + diagtime + age + prior,
    data   = veteran,
    ntree  = 100,
    nsplit = 5
  )
}

test_that("survival forest is detected as is_surv = TRUE", {
  rf <- make_veteran_rf()
  expect_true(grepl("surv", rf$family, ignore.case = TRUE))
  expect_false(is.null(rf$time.interest))
  expect_gt(length(rf$time.interest), 0)
})

test_that("partial.time values are snapped to time.interest grid", {
  rf <- make_veteran_rf()
  ti <- rf$time.interest

  # Pick a target time that almost certainly is not exactly in time.interest
  target <- mean(range(ti))  # midpoint of observed event times
  snapped <- ti[which.min(abs(ti - target))]

  # snapped must be an exact member of time.interest
  expect_true(snapped %in% ti)
  # and it should be closer to target than any other grid point
  diffs <- abs(ti - target)
  expect_equal(snapped, ti[which.min(diffs)])
})

test_that("gg_partial_rfsrc survival: default partial.time uses quartiles", {
  rf <- make_veteran_rf()
  ti <- rf$time.interest

  # When partial.time = NULL, three quartile-snapped times are used.
  # We can verify this by inspecting how many distinct time values appear
  # in the output (should be 3 unless quartile snapping collapses duplicates).
  result <- gg_partial_rfsrc(rf, xvar.names = "karno")

  expect_type(result, "list")
  expect_named(result, c("continuous", "categorical"))
  expect_gt(nrow(result$continuous), 0)
  # time column should be present in survival output
  expect_true("time" %in% colnames(result$continuous))
  # at most 3 distinct time values (one per quartile)
  expect_lte(length(unique(result$continuous$time)), 3)
})

test_that("gg_partial_rfsrc survival: explicit partial.time is snapped and used", {
  rf <- make_veteran_rf()
  ti <- rf$time.interest
  # Target the median event time
  t_med <- ti[which.min(abs(ti - median(ti)))]

  result <- gg_partial_rfsrc(rf, xvar.names = "karno", partial.time = t_med)

  expect_type(result, "list")
  expect_gt(nrow(result$continuous), 0)
  expect_true("time" %in% colnames(result$continuous))
  # The only time value in the output should be (close to) t_med
  expect_true(all(abs(result$continuous$time - t_med) < 1e-9))
})

test_that("gg_partial_rfsrc survival: multiple partial.time values produce one row-set per time", {
  rf <- make_veteran_rf()
  ti <- rf$time.interest
  t1 <- ti[which.min(abs(ti - quantile(ti, 0.25)))]
  t2 <- ti[which.min(abs(ti - quantile(ti, 0.75)))]
  # Ensure we actually have two distinct snapped times
  if (t1 == t2) skip("quartile times collapsed to same grid point")

  result <- gg_partial_rfsrc(rf, xvar.names = "karno", partial.time = c(t1, t2))

  expect_type(result, "list")
  n_times <- length(unique(result$continuous$time))
  expect_equal(n_times, 2L)
})

test_that("gg_partial_rfsrc survival: returns correct column names", {
  rf <- make_veteran_rf()
  ti <- rf$time.interest
  t_med <- ti[which.min(abs(ti - median(ti)))]

  result <- gg_partial_rfsrc(rf, xvar.names = "karno", partial.time = t_med)

  expect_true(all(c("x", "yhat", "name", "time") %in% colnames(result$continuous)))
})

test_that("gg_partial_rfsrc survival: mortality carries no time column", {
  # Mortality is summed over every event time, so partial.rfsrc() returns one
  # value per x whatever partial.time holds. Stamping the (default three)
  # time points onto it was an error: "replacement has 3 rows, data has 23".
  rf <- make_veteran_rf()
  ti <- rf$time.interest

  result <- gg_partial_rfsrc(rf, xvar.names = c("age", "trt"),
                             partial.type = "mort", n_eval = 6)

  expect_false("time" %in% colnames(result$continuous))
  expect_false("time" %in% colnames(result$categorical))
  expect_equal(nrow(result$continuous), 6L)
  # One prediction per training observation per level of trt.
  expect_equal(nrow(result$categorical), 2L * rf$n)
  expect_equal(attr(result, "partial.type"), "mort")

  # The horizon asked for does not change the answer.
  early <- gg_partial_rfsrc(rf, xvar.names = "age", partial.type = "mort",
                            partial.time = ti[2], n_eval = 6)
  expect_false("time" %in% colnames(early$continuous))
  expect_equal(early$continuous$yhat, result$continuous$yhat)
})

test_that("plot.gg_partial_rfsrc labels mortality in both panels", {
  rf <- make_veteran_rf()
  result <- gg_partial_rfsrc(rf, xvar.names = c("age", "trt"),
                             partial.type = "mort", n_eval = 6)

  cont <- result
  cont$categorical <- cont$categorical[0, ]
  expect_equal(plot(cont)$labels$y, "Predicted Mortality")

  cat_only <- result
  cat_only$continuous <- cat_only$continuous[0, ]
  expect_equal(plot(cat_only)$labels$y, "Predicted Mortality")

  # Both panels: continuous gets three quarters of the height, and the
  # categorical boxes draw no outliers.
  both <- plot(result)
  expect_equal(both$patches$layout$heights, c(3, 1))
  expect_false(both[[2]]$layers[[1]]$geom_params$outliers)

  # With xvar2.name the panels take the grp branch; the label must follow.
  grouped <- gg_partial_rfsrc(rf, xvar.names = "age", xvar2.name = "trt",
                              partial.type = "mort", n_eval = 6)
  gg <- plot(grouped)
  expect_equal(gg$labels$y, "Predicted Mortality")
  expect_equal(gg$labels$colour, "Group")
})

test_that("plot.gg_partial_rfsrc continuous panel keeps time and grp apart", {
  # A survival forest with xvar2.name carries both columns. Grouping the lines
  # by time alone joins every level of the second variable into one zigzag.
  rf <- make_veteran_rf()
  result <- gg_partial_rfsrc(rf, xvar.names = "age", xvar2.name = "trt",
                             n_eval = 6)
  n_time <- length(unique(result$continuous$time))

  built <- ggplot2::ggplot_build(plot(result))$data[[1]]
  # One panel per level of trt, one line per time point in each.
  expect_equal(length(unique(built$PANEL)), 2L)
  lines <- split(built, list(built$PANEL, built$group), drop = TRUE)
  expect_equal(length(lines), 2L * n_time)
  for (line in lines) {
    expect_equal(nrow(line), 6L)
    expect_false(anyDuplicated(line$x) > 0)
  }
})

test_that("gg_partial_rfsrc accepts a factor xvar2.name", {
  # partial.rfsrc() wants a factor's integer codes; the labels were passed,
  # and it stopped with "partial values for 'trt' must be a nonempty finite
  # numeric vector".
  skip_if_not_installed("randomForestSRC")
  skip_if_not_installed("survival")
  veteran <- survival::veteran
  Surv    <- survival::Surv # nolint: object_name_linter
  veteran$trt_f <- factor(veteran$trt, labels = c("standard", "test"))
  set.seed(42)
  rf <- randomForestSRC::rfsrc(Surv(time, status) ~ trt_f + karno + age,
                               data = veteran, ntree = 30, nsplit = 5)

  result <- gg_partial_rfsrc(rf, xvar.names = "age", xvar2.name = "trt_f",
                             partial.time = rf$time.interest[20], n_eval = 6)

  grp <- result$continuous$grp
  expect_s3_class(grp, "factor")
  expect_equal(levels(grp), c("standard", "test"))
  expect_equal(as.vector(table(grp)), c(6L, 6L))

  # The codes reach partial.rfsrc() as the levels they stand for: each group
  # matches a direct call holding trt_f at that code.
  xval <- unique(result$continuous$x)
  for (code in 1:2) {
    direct <- randomForestSRC::get.partial.plot.data(
      randomForestSRC::partial.rfsrc(
        rf, partial.xvar = "age", partial.values = xval,
        partial.xvar2 = "trt_f", partial.values2 = code,
        partial.time = rf$time.interest[20], partial.type = "surv"
      )
    )
    expect_equal(result$continuous$yhat[as.integer(grp) == code],
                 as.numeric(direct$yhat))
  }
  expect_false(isTRUE(all.equal(result$continuous$yhat[grp == "standard"],
                                result$continuous$yhat[grp == "test"])))

  expect_s3_class(plot(result), "ggplot")
})

# ---- yhat scale / ylabel provenance (issue #15) ---------------------------

test_that("gg_partial passes yhat through unscaled", {
  # Guards issue #15. randomForestSRC::plot.variable() defaults to
  # surv.type = "mort", so a survival forest's yhat is *mortality* (an
  # expected event count), not a survival probability. It only superficially
  # resembles a percentage. Any rescaling here (e.g. dividing by 100 to
  # "match" gg_variable's [0, 1]) would silently corrupt it into a
  # meaningless quantity.
  mock_dta <- make_mock_partial_data()
  result <- gg_partial(mock_dta)

  expect_equal(
    result$continuous$yhat,
    mock_dta$plotthis$Wind$yhat
  )
})

test_that("gg_partial records the ylabel describing the plotted quantity", {
  mock_dta <- make_mock_partial_data()
  mock_dta$ylabel <- "mortality"

  result <- gg_partial(mock_dta)
  expect_equal(attr(result, "ylabel"), "mortality")
})

test_that("gg_partial tolerates part_dta with no ylabel", {
  mock_dta <- make_mock_partial_data()  # helper supplies no ylabel
  result <- gg_partial(mock_dta)

  expect_null(attr(result, "ylabel"))
  expect_s3_class(result, "gg_partial")
})

test_that("plot.gg_partial labels the y axis with the recorded quantity", {
  mock_dta <- make_mock_partial_data()
  mock_dta$ylabel <- "mortality"

  gg <- plot(gg_partial(mock_dta))
  # continuous and categorical are combined by patchwork; check the first panel
  expect_equal(gg[[1]]$labels$y, "mortality")
})

test_that("plot.gg_partial falls back to 'Partial Effect' with no ylabel", {
  mock_dta <- make_mock_partial_data()

  gg <- plot(gg_partial(mock_dta))
  expect_equal(gg[[1]]$labels$y, "Partial Effect")
})

# ---- labels= on plot.gg_partial() (Task 6) --------------------------------

test_that("plot.gg_partial labels facet strips", {
  skip_if_not_installed("ggplot2", "4.0.0")
  set.seed(42)
  gg_dta <- list(
    continuous = data.frame(x = rep(1:5, 2),
                            yhat = rnorm(10),
                            name = rep(c("bpd", "vis"), each = 5),
                            stringsAsFactors = FALSE),
    categorical = NULL
  )
  class(gg_dta) <- c("gg_partial", "list")
  p <- plot(gg_dta, labels = c(bpd = "BP Diastole"))
  # NOTE: ggplot2 4.x separates build from render. ggplot_build(p)$layout$layout$name
  # holds the faceting variable's DATA values, not the rendered strip text, and returns
  # raw names whether or not a labeller is attached. Strip text must be read with
  # get_strip_labels(), which walks the same format_strip_labels() path as the renderer.
  strips <- as.character(ggplot2::get_strip_labels(p)$facets$name)
  expect_true(all(c("BP Diastole", "vis") %in% strips))
})

test_that("plot.gg_partial layers still carry data when labelled", {
  set.seed(42)
  gg_dta <- list(
    continuous = data.frame(x = rep(1:5, 2),
                            yhat = rnorm(10),
                            name = rep(c("bpd", "vis"), each = 5),
                            stringsAsFactors = FALSE),
    categorical = NULL
  )
  class(gg_dta) <- c("gg_partial", "list")
  built <- ggplot2::ggplot_build(plot(gg_dta, labels = c(bpd = "BP Diastole")))
  expect_gt(nrow(built$data[[1]]), 0L)
})

test_that("plot.gg_partial labels the categorical facet strips", {
  skip_if_not_installed("ggplot2", "4.0.0")
  # Both tests above build continuous-only data, so the categorical
  # facet_wrap()'s labeller was never asserted -- this pins it.
  set.seed(42)
  gg_dta <- list(
    continuous = NULL,
    categorical = data.frame(x = rep(1:2, 2),
                             yhat = rnorm(4),
                             name = rep(c("sex", "vis"), each = 2),
                             stringsAsFactors = FALSE)
  )
  class(gg_dta) <- c("gg_partial", "list")
  p <- plot(gg_dta, labels = c(sex = "Sex"))
  strips <- as.character(ggplot2::get_strip_labels(p)$facets$name)
  expect_true(all(c("Sex", "vis") %in% strips))
})

## ---- categorical panels draw the per-observation spread (issue #299) -------

# The categorical frame holds one prediction per observation per level, so a
# bar with stat = "identity" stacked them and the axis read as their sum.
cat_mock <- function(cls) {
  dta <- data.frame(
    x    = factor(rep(c("a", "b"), each = 4)),
    yhat = c(0.2, 0.4, 0.6, 0.8, 0.1, 0.2, 0.3, 0.4),
    name = "g"
  )
  structure(list(continuous = NULL, categorical = dta), class = cls)
}

cat_mock_by <- function(cls, col, values) {
  base <- cat_mock(cls)$categorical
  dta <- do.call(rbind, lapply(values, function(val) {
    base[[col]] <- val
    base
  }))
  structure(list(continuous = NULL, categorical = dta), class = cls)
}

test_that("categorical partial panels are boxplots on the response scale", {
  for (cls in c("gg_partial", "gg_partial_rfsrc")) {
    gg <- plot(cat_mock(cls))
    expect_s3_class(gg$layers[[1]]$geom, "GeomBoxplot")
    built <- ggplot2::ggplot_build(gg)$data[[1]]
    expect_equal(built$middle, c(0.5, 0.25))
    # Nothing is drawn above the largest single prediction.
    expect_lte(max(built$ymax_final), 0.8)
  }
})

test_that("plot.gg_partial_rfsrc splits categorical boxes by time and by grp", {
  by_time <- plot(cat_mock_by("gg_partial_rfsrc", "time", c(30, 90)))
  built <- ggplot2::ggplot_build(by_time)$data[[1]]
  expect_equal(nrow(built), 4L)
  expect_equal(length(unique(built$fill)), 2L)
  expect_equal(by_time$labels$fill, "Time")

  by_grp <- plot(cat_mock_by("gg_partial_rfsrc", "grp", c(1, 2)))
  built <- ggplot2::ggplot_build(by_grp)$data[[1]]
  expect_equal(nrow(built), 4L)
  expect_equal(by_grp$labels$fill, "Group")
})

test_that("plot.gg_partial splits categorical boxes by model", {
  # A numeric label is a continuous fill unless it is made a factor, and a
  # continuous fill does not split the boxes.
  for (models in list(c("tuned", "default"), c(1, 2))) {
    gg <- plot(cat_mock_by("gg_partial", "model", models))
    built <- ggplot2::ggplot_build(gg)$data[[1]]
    expect_equal(nrow(built), 4L)
    expect_equal(length(unique(built$fill)), 2L)
  }
})

test_that("plot.gg_partial_rfsrc keeps time and grp apart when both are present", {
  # A survival forest with xvar2.name carries both columns.
  mock <- cat_mock_by("gg_partial_rfsrc", "time", c(30, 90))
  both <- do.call(rbind, lapply(c(1, 2), function(val) {
    mock$categorical$grp <- val
    mock$categorical
  }))
  mock$categorical <- both
  built <- ggplot2::ggplot_build(plot(mock))$data[[1]]
  # 2 levels x 2 time points x 2 groups, the groups in separate panels.
  expect_equal(nrow(built), 8L)
  expect_equal(length(unique(built$PANEL)), 2L)
  expect_equal(length(unique(built$fill)), 2L)
})

test_that("gg_partial_rfsrc labels factor levels by the model's coding, not newx's", {
  # partial.rfsrc() imposes a level by its code in the fitted model. Codes were
  # taken from newx's levels, so re-levelling a factor in newx swapped the
  # labels on both xvar.names and xvar2.name.
  set.seed(42)
  dta <- data.frame(x = rnorm(120), g = factor(rep(c("lo", "hi"), 60),
                                               levels = c("lo", "hi")))
  dta$y <- dta$x + 3 * (dta$g == "hi") + rnorm(120, sd = 0.1)
  rf <- randomForestSRC::rfsrc(y ~ x + g, data = dta, ntree = 50)
  swapped <- rf$xvar
  swapped$g <- factor(as.character(swapped$g), levels = c("hi", "lo"))

  by_level <- function(pd, frame, col) {
    tapply(pd[[frame]]$yhat, as.character(pd[[frame]][[col]]), mean)
  }
  as_fit <- gg_partial_rfsrc(rf, xvar.names = "g")
  as_new <- gg_partial_rfsrc(rf, xvar.names = "g", newx = swapped)
  expect_equal(by_level(as_new, "categorical", "x"),
               by_level(as_fit, "categorical", "x"))
  expect_gt(by_level(as_fit, "categorical", "x")[["hi"]],
            by_level(as_fit, "categorical", "x")[["lo"]])

  # trim = 0: a newx grid is not trimmed, so the default grid must not be.
  grp_fit <- gg_partial_rfsrc(rf, xvar.names = "x", xvar2.name = "g", n_eval = 4,
                              trim = 0)
  grp_new <- gg_partial_rfsrc(rf, xvar.names = "x", xvar2.name = "g",
                              newx = swapped, n_eval = 4)
  expect_equal(by_level(grp_new, "continuous", "grp"),
               by_level(grp_fit, "continuous", "grp"))

  # A level the forest never saw is an error, not a silent relabel.
  unseen <- rf$xvar
  unseen$g <- factor(ifelse(unseen$g == "hi", "mid", "lo"))
  expect_error(gg_partial_rfsrc(rf, xvar.names = "g", newx = unseen),
               "not trained on")
})

test_that("plot.gg_partial gives continuous panels 3:1 height, no outliers", {
  gg <- plot(gg_partial(make_mock_partial_data()))
  expect_equal(gg$patches$layout$heights, c(3, 1))
  expect_false(gg[[2]]$layers[[1]]$geom_params$outliers)
})
