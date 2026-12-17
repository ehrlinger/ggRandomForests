# Tests for gg_partial_varpro (Phase 1: A-path extractor)
# C-path tests are in Task 6.

# Whole file skipped on CRAN: CRAN declined 4.1.0 at the incoming pretest
# for an overall check time over ten minutes. gg_partial_varpro() and its
# plot() method are still exercised on CRAN by
# test_gg_partial_varpro_cat_labels.R.
skip_on_cran()

## ── Helper: mock partialpro data ────────────────────────────────────────────
make_mock_vpro_data <- function(n_obs = 30, n_pts = 15) {
  set.seed(42)
  list(
    age = list(
      xvirtual    = seq(30, 80, length.out = n_pts),   # continuous: 15 > 10
      xorg        = sample(seq(30, 80, by = 5), n_obs, replace = TRUE),
      yhat.par    = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
      yhat.nonpar = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
      yhat.causal = matrix(rnorm(n_obs * n_pts), nrow = n_obs)
    ),
    sex = list(
      xvirtual    = c(0, 1),                           # categorical: 2 <= 10
      xorg        = sample(c(0, 1), n_obs, replace = TRUE),
      yhat.par    = matrix(rnorm(n_obs * 2), nrow = n_obs),
      yhat.nonpar = matrix(rnorm(n_obs * 2), nrow = n_obs),
      yhat.causal = matrix(rnorm(n_obs * 2), nrow = n_obs)
    )
  )
}

## ── Input validation ─────────────────────────────────────────────────────────
test_that("gg_partial_varpro: neither part_dta nor object → stop", {
  expect_error(gg_partial_varpro(), regexp = "at least one")
})

test_that("gg_partial_varpro: scale='surv' without object → stop", {
  expect_error(
    gg_partial_varpro(part_dta = make_mock_vpro_data(), scale = "surv"),
    regexp = "requires 'object'"
  )
})

test_that("gg_partial_varpro: scale='chf' without object → stop", {
  expect_error(
    gg_partial_varpro(part_dta = make_mock_vpro_data(), scale = "chf"),
    regexp = "requires 'object'"
  )
})

test_that("gg_partial_varpro: scale='rmst' part_dta-only no longer needs time", {
  # 3.3.0: tau defaults when recomputing from object; with part_dta only there
  # is nothing to recompute, so this is a label-only call and must not error.
  expect_no_error(suppressWarnings(
    gg_partial_varpro(part_dta = make_mock_vpro_data(), scale = "rmst")))
})

test_that("gg_partial_varpro: precomputed part_dta skips the default-tau path", {
  # With part_dta supplied the call is label-only: the default-tau logic must
  # NOT run (no 'default horizon' message, and no call to .default_surv_tau,
  # which would error on a non-survival rf).
  fake <- structure(list(family = "surv", x = data.frame(a = 1),
                         xvar.names = "a", max.tree = 1L,
                         rf = list(time.interest = c(1, 2, 3))),
                    class = "varpro")
  expect_no_error(suppressWarnings(
    gg_partial_varpro(part_dta = make_mock_vpro_data(), object = fake,
                      scale = "rmst")))
  expect_message(
    suppressWarnings(gg_partial_varpro(part_dta = make_mock_vpro_data(),
                                       object = fake, scale = "rmst")),
    NA)   # no 'using default horizon' message
})

## ── Class & structure ────────────────────────────────────────────────────────
test_that("gg_partial_varpro returns gg_partial_varpro class", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_s3_class(result, "gg_partial_varpro")
})

test_that("gg_partial_varpro has continuous and categorical elements", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_named(result, c("continuous", "categorical"))
  expect_s3_class(result$continuous, "data.frame")
  expect_s3_class(result$categorical, "data.frame")
})

test_that("gg_partial_varpro continuous has required columns", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_true(all(c("variable", "parametric", "nonparametric", "causal", "name")
                  %in% colnames(result$continuous)))
})

test_that("gg_partial_varpro categorical has required columns", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_true(all(c("parametric", "nonparametric", "causal", "variable", "name")
                  %in% colnames(result$categorical)))
})

test_that("gg_partial_varpro continuous: one row per xvirtual point (age)", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  age_rows <- result$continuous[result$continuous$name == "age", ]
  expect_equal(nrow(age_rows), 15L)
})

test_that("gg_partial_varpro: age is continuous, sex is categorical", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_true("age" %in% result$continuous$name)
  expect_false("age" %in% result$categorical$name)
  expect_true("sex" %in% result$categorical$name)
  expect_false("sex" %in% result$continuous$name)
})

## ── Provenance attribute ─────────────────────────────────────────────────────
test_that("gg_partial_varpro attaches provenance list attr", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  prov <- attr(result, "provenance")
  expect_type(prov, "list")
  expect_true(all(c("family", "scale", "rmst_tau", "xvar.names", "n", "path",
                    "source", "ntree")
                  %in% names(prov)))
})

test_that("gg_partial_varpro: provenance path = 'A' for A-path", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_equal(attr(result, "provenance")$path, "A")
})

## ── Scale resolution ─────────────────────────────────────────────────────────
test_that("gg_partial_varpro: scale='auto' no object → prov scale='generic'", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_equal(attr(result, "provenance")$scale, "generic")
})

test_that("gg_partial_varpro: scale='mortality' recorded in provenance", {
  result <- gg_partial_varpro(make_mock_vpro_data(), scale = "mortality")
  expect_equal(attr(result, "provenance")$scale, "mortality")
})

test_that("gg_partial_varpro: scale='rmst' with time stored in provenance", {
  # precomputed part_dta → label-only RMST (warns); provenance still records it
  result <- suppressWarnings(
    gg_partial_varpro(make_mock_vpro_data(), scale = "rmst", time = 365)
  )
  prov <- attr(result, "provenance")
  expect_equal(prov$scale, "rmst")
  expect_equal(prov$rmst_tau, 365)
})

## ── nvars + model ────────────────────────────────────────────────────────────
test_that("gg_partial_varpro: nvars=1 processes only first variable", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data(), nvars = 1))
  expect_true("age" %in% result$continuous$name)
  expect_equal(nrow(result$categorical), 0L)
})

test_that("gg_partial_varpro: model arg adds column", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data(), model = "forest1"))
  expect_true("model" %in% colnames(result$continuous))
  expect_true("model" %in% colnames(result$categorical))
  expect_equal(unique(result$continuous$model), "forest1")
})

test_that("gg_partial_varpro: no model arg → no model column", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_false("model" %in% colnames(result$continuous))
})

## ── Numeric/structural tests ──────────────────────────────────────────────────
test_that("gg_partial_varpro: continuous parametric equals colMeans(yhat.par)", {
  d      <- make_mock_vpro_data()
  result <- suppressWarnings(gg_partial_varpro(d))
  expected <- colMeans(d$age$yhat.par, na.rm = TRUE)
  expect_equal(result$continuous$parametric[result$continuous$name == "age"],
               expected)
})

test_that("gg_partial_varpro: categorical sex has n_obs * 2 rows", {
  result  <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  sex_rows <- result$categorical[result$categorical$name == "sex", ]
  expect_equal(nrow(sex_rows), 30L * 2L)
})

## ── plot.gg_partial_varpro (A-path) ──────────────────────────────────────────
test_that("plot.gg_partial_varpro: continuous-only returns ggplot", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data(), nvars = 1))
  gg <- plot(result)
  expect_s3_class(gg, "ggplot")
})

test_that("plot.gg_partial_varpro: both cont + cat returns ggplot", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  gg <- plot(result)
  expect_s3_class(gg, "ggplot")
})

test_that("plot.gg_partial_varpro: type arg selects effect columns", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data(), nvars = 1))
  gg <- plot(result, type = "parametric")
  expect_s3_class(gg, "ggplot")
})

test_that("plot.gg_partial_varpro: scale='mortality' → honest y-label", {
  result <- gg_partial_varpro(make_mock_vpro_data(), nvars = 1,
                               scale = "mortality")
  gg <- plot(result)
  expect_true(grepl("mortality|Ensemble|expected", gg$labels$y,
                    ignore.case = TRUE))
})

test_that("plot.gg_partial_varpro: scale='rmst' with time → RMST y-label", {
  result <- suppressWarnings(
    gg_partial_varpro(make_mock_vpro_data(), nvars = 1,
                      scale = "rmst", time = 365)
  )
  gg <- plot(result)
  expect_true(grepl("RMST|365", gg$labels$y))
})

## ── autoplot / print / summary ───────────────────────────────────────────────
test_that("autoplot.gg_partial_varpro: returns ggplot", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  expect_s3_class(ggplot2::autoplot(result), "ggplot")
})

test_that("print.gg_partial_varpro: returns x invisibly", {
  result <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  out <- capture.output(ret <- print(result))
  expect_identical(ret, result)
  expect_true(any(grepl("gg_partial_varpro", out)))
})

test_that("summary.gg_partial_varpro: returns summary.gg", {
  result  <- suppressWarnings(gg_partial_varpro(make_mock_vpro_data()))
  s       <- summary(result)
  expect_s3_class(s, "summary.gg")
})

## ── RMST integration helper (.rmst_from_survival) ────────────────────────────
test_that(".rmst_from_survival integrates a step survival curve to tau", {
  times <- c(1, 2, 3)
  surv  <- matrix(c(0.8, 0.5, 0.2), nrow = 1)   # S(1), S(2), S(3)
  # [0,1) S=1, [1,2) S=0.8, [2,3) S=0.5  → 1 + 0.8 + 0.5 = 2.3
  expect_equal(ggRandomForests:::.rmst_from_survival(surv, times, tau = 3), 2.3)
  # tau = 2.5 caps the last interval at width 0.5 → 1 + 0.8 + 0.25 = 2.05
  expect_equal(ggRandomForests:::.rmst_from_survival(surv, times, tau = 2.5), 2.05)
  # tau = 0.5 lands inside the first (S=1) interval → 0.5
  expect_equal(ggRandomForests:::.rmst_from_survival(surv, times, tau = 0.5), 0.5)
})

test_that(".rmst_from_survival accepts a bare numeric vector (single curve)", {
  out <- ggRandomForests:::.rmst_from_survival(c(0.8, 0.5, 0.2), c(1, 2, 3),
                                               tau = 3)
  expect_equal(out, 2.3)            # same as the 1-row matrix case
})

test_that(".rmst_from_survival errors on a time-grid / column mismatch", {
  # surv has 3 columns but only 2 time points -> must fail loud, not misalign
  expect_error(
    ggRandomForests:::.rmst_from_survival(matrix(c(0.9, 0.6, 0.3), nrow = 1),
                                          c(1, 2), tau = 2),
    regexp = "grids must match|time point"
  )
})

test_that(".resolve_varpro_scale maps 'auto' by family, passes others through", {
  # 3.3.0: bounded/interpretable defaults
  expect_equal(ggRandomForests:::.resolve_varpro_scale("auto", "surv"),  "surv")
  expect_equal(ggRandomForests:::.resolve_varpro_scale("auto", "class"), "prob")
  expect_equal(ggRandomForests:::.resolve_varpro_scale("auto", "regr"),
               "generic")
  expect_equal(suppressWarnings(
    ggRandomForests:::.resolve_varpro_scale("auto", NA_character_)),
               "generic")
  # explicit scales returned unchanged
  expect_equal(ggRandomForests:::.resolve_varpro_scale("rmst", "surv"), "rmst")
  expect_equal(ggRandomForests:::.resolve_varpro_scale("odds", "class"), "odds")
})

## ── v3.3.0 scale transform + bounded predicate ───────────────────────────────
test_that(".scale_transform applies prob/odds/identity", {
  z <- matrix(c(0, log(3)), nrow = 1)        # log-odds: 0->.5, log(3)->.75
  expect_equal(ggRandomForests:::.scale_transform(z, "prob"),
               matrix(c(0.5, 0.75), nrow = 1))
  expect_equal(ggRandomForests:::.scale_transform(z, "odds"),
               matrix(c(1, 3), nrow = 1))
  for (s in c("logodds", "generic", "surv", "rmst", "mortality"))
    expect_equal(ggRandomForests:::.scale_transform(z, s), z)
})

test_that(".is_bounded_scale flags prob/odds/surv only", {
  for (s in c("prob", "odds", "surv"))
    expect_true(ggRandomForests:::.is_bounded_scale(s))
  for (s in c("logodds", "generic", "mortality", "rmst", "chf"))
    expect_false(ggRandomForests:::.is_bounded_scale(s))
})

## ── v3.3.0 conversion in the extractor (mean of probabilities) ───────────────
test_that("gg_partial_varpro: scale='prob' is mean of plogis, causal NA", {
  d <- make_mock_vpro_data()
  res <- suppressWarnings(gg_partial_varpro(d, scale = "prob"))  # no object
  age <- res$continuous[res$continuous$name == "age", ]
  expected <- colMeans(stats::plogis(d$age$yhat.par), na.rm = TRUE)
  expect_equal(age$parametric, expected)
  expect_true(all(age$parametric >= 0 & age$parametric <= 1))
  expect_true(all(is.na(res$continuous$causal)))
})

test_that("gg_partial_varpro: scale='logodds' keeps raw values + causal", {
  d <- make_mock_vpro_data()
  res <- gg_partial_varpro(d, scale = "logodds")
  age <- res$continuous[res$continuous$name == "age", ]
  expect_equal(age$parametric, colMeans(d$age$yhat.par, na.rm = TRUE))
  expect_false(all(is.na(res$continuous$causal)))
})

## ── v3.3.0 survival probability at tau (pure) + default-tau fallback ──────────
test_that(".surv_at_tau pulls S(tau) snapped to nearest event time", {
  surv  <- matrix(c(0.9, 0.6, 0.3), nrow = 1)
  times <- c(1, 2, 3)
  expect_equal(ggRandomForests:::.surv_at_tau(surv, times, 2),   0.6)
  expect_equal(ggRandomForests:::.surv_at_tau(surv, times, 2.1), 0.6)
  expect_equal(ggRandomForests:::.surv_at_tau(surv, times, 3),   0.3)
})

test_that(".default_surv_tau falls back to median(time.interest)", {
  fake <- list(rf = list(time.interest = c(2, 4, 6, 8)))
  expect_equal(ggRandomForests:::.default_surv_tau(fake), 5)
})

## ── v3.3.0 y-axis labels ─────────────────────────────────────────────────────
test_that(".partial_varpro_ylabel: prob/odds/logodds/surv labels", {
  lab <- ggRandomForests:::.partial_varpro_ylabel
  expect_match(lab(list(scale = "prob", target = "yes")),    "P\\(Y = yes\\)")
  expect_match(lab(list(scale = "odds", target = "yes")),    "Odds\\(Y = yes\\)")
  expect_match(lab(list(scale = "logodds", target = "yes")), "Log-odds")
  expect_equal(lab(list(scale = "prob", target = NA)),       "Probability")
  expect_match(lab(list(scale = "surv", rmst_tau = 1000)),
               "Survival probability at t = 1000")
})

## ── v3.3.0 plot: causal hidden on bounded scales ─────────────────────────────
test_that("plot.gg_partial_varpro: bounded scale drops causal, warns if asked", {
  d   <- make_mock_vpro_data()
  res <- suppressWarnings(gg_partial_varpro(d, nvars = 1, scale = "prob"))
  expect_s3_class(plot(res), "ggplot")
  expect_warning(plot(res, type = "causal"), regexp = "causal")
})

test_that(".rmst_from_survival is vectorised over rows and bounded by tau", {
  times <- c(1, 2, 3, 4)
  surv  <- rbind(c(0.9, 0.7, 0.4, 0.1),
                 c(0.5, 0.3, 0.2, 0.1))
  out <- ggRandomForests:::.rmst_from_survival(surv, times, tau = 4)
  expect_length(out, 2L)
  expect_true(all(out <= 4))          # RMST(tau) <= tau
  expect_true(out[1] > out[2])        # higher survival → larger RMST
})

## ── RMST guardrails ──────────────────────────────────────────────────────────
test_that("gg_partial_varpro: scale='rmst' with precomputed part_dta warns", {
  expect_warning(
    gg_partial_varpro(part_dta = make_mock_vpro_data(), scale = "rmst",
                      time = 365),
    regexp = "cannot drive|precomputed"
  )
})

test_that("gg_partial_varpro: 'time' on a scale that ignores it warns", {
  expect_warning(
    gg_partial_varpro(make_mock_vpro_data(), scale = "mortality", time = 365),
    regexp = "ignored"
  )
})

test_that("gg_partial_varpro: scale='rmst' on a non-survival fit errors", {
  fake <- structure(list(family = "regr", rf = list()), class = "varpro")
  expect_error(
    gg_partial_varpro(object = fake, scale = "rmst", time = 1),
    regexp = "survival varpro fit"
  )
})

test_that("gg_partial_varpro: non-scalar / non-finite 'time' errors", {
  expect_error(
    gg_partial_varpro(make_mock_vpro_data(), scale = "rmst", time = c(1, 2)),
    regexp = "single finite numeric"
  )
  expect_error(
    gg_partial_varpro(make_mock_vpro_data(), scale = "rmst", time = NA_real_),
    regexp = "single finite numeric"
  )
})

test_that("gg_partial_varpro: tau below the first event time is not flagged", {
  # tau < min(time.interest) is valid (S(t)=1 on [0, t1)), so no truncation warning
  ti <- c(10, 20, 30)
  fake <- structure(list(family = "surv", rf = list(time.interest = ti)),
                    class = "varpro")
  expect_no_warning(
    ggRandomForests:::.warn_varpro_rmst(NULL, fake, "rmst", time = 5)
  )
  # tau beyond the largest event time IS flagged
  expect_warning(
    ggRandomForests:::.warn_varpro_rmst(NULL, fake, "rmst", time = 40),
    regexp = "exceeds the model's largest event time|truncated"
  )
})

## ── RMST learner end-to-end (real varpro fit) ────────────────────────────────
test_that("gg_partial_varpro: scale='rmst' is genuinely tau-dependent", {
  skip_on_cran()                      # varpro fit + 2 partialpro calls (~15 s)
  skip_if_not_installed("randomForestSRC")
  skip_if_not_installed("varPro")
  set.seed(11)
  pbc <- get(utils::data("pbc", package = "randomForestSRC",
                         envir = environment()))
  pbc <- pbc[stats::complete.cases(pbc), ]
  vp  <- varPro::varpro(Surv(days, status) ~ ., pbc, ntree = 60, nvar = 3)

  r_short <- gg_partial_varpro(object = vp, scale = "rmst", time = 500,
                               nvars = 1)
  r_long  <- gg_partial_varpro(object = vp, scale = "rmst", time = 2000,
                               nvars = 1)

  expect_s3_class(r_short, "gg_partial_varpro")
  expect_equal(attr(r_short, "provenance")$scale, "rmst")
  expect_equal(attr(r_short, "provenance")$rmst_tau, 500)

  # RMST(500) is bounded by 500; the two horizons must differ (not MC noise).
  expect_true(all(r_short$continuous$parametric <= 500 + 1e-6))
  expect_gt(
    max(abs(r_long$continuous$parametric - r_short$continuous$parametric)),
    50
  )

  # Default (mortality) recompute exercises the plain partialpro(object) path.
  r_mort <- gg_partial_varpro(object = vp, scale = "mortality", nvars = 1)
  expect_s3_class(r_mort, "gg_partial_varpro")
  expect_equal(attr(r_mort, "provenance")$scale, "mortality")

  # '...' is forwarded to partialpro(): xvar.names restricts which variables
  # are computed (instead of falling back to get.topvars()).
  one  <- varPro::get.topvars(vp)[1]
  r1   <- gg_partial_varpro(object = vp, scale = "rmst", time = 500,
                            xvar.names = one)
  vars <- unique(c(
    if (nrow(r1$continuous)  > 0) as.character(r1$continuous$name),
    if (nrow(r1$categorical) > 0) as.character(r1$categorical$name)
  ))
  expect_equal(vars, one)
})

test_that("gg_partial_varpro: '...' with a precomputed part_dta warns", {
  expect_warning(
    gg_partial_varpro(make_mock_vpro_data(), xvar.names = "age"),
    regexp = "ignored because 'part_dta'"
  )
})

## ── Helper: mock C-path varpro object ────────────────────────────────────────
make_mock_cpath <- function(xvar_subset = NULL) {
  skip_if_not_installed("randomForestSRC")
  set.seed(7)
  veteran_data <- survival::veteran
  rf <- randomForestSRC::rfsrc(
    Surv(time, status) ~ .,
    data = veteran_data, ntree = 30, importance = FALSE
  )
  xnames <- if (is.null(xvar_subset)) rf$xvar.names else rf$xvar.names[xvar_subset]
  x      <- if (is.null(xvar_subset)) rf$xvar else rf$xvar[, xnames, drop = FALSE]
  vp <- list(rf = rf, family = "surv", xvar.names = xnames,
             x = x, max.tree = 30L)
  class(vp) <- "varpro"
  list(vp = vp, rf = rf)
}

## ── .rmst_learner closure (small rfsrc fit; no varpro grow → CRAN-safe) ───────
test_that(".rmst_learner returns RMST(tau) for OOB and newdata calls", {
  skip_if_not_installed("randomForestSRC")
  m       <- make_mock_cpath()
  tau     <- stats::median(m$rf$time.interest)
  learner <- ggRandomForests:::.rmst_learner(list(rf = m$rf), tau)

  oob <- learner()                              # missing(newx) → OOB branch
  nd  <- learner(survival::veteran[1:5, ])      # newdata branch
  expect_length(oob, nrow(m$rf$xvar))
  expect_length(nd, 5L)
  expect_true(all(oob >= 0 & oob <= tau + 1e-6))
})

## ── v3.3.0 survival S(t) learner + default tau (rfsrc fit; no varpro grow) ────
test_that(".surv_learner returns S(tau) in [0,1] for OOB and newdata", {
  skip_if_not_installed("randomForestSRC")
  m       <- make_mock_cpath()
  tau     <- stats::median(m$rf$time.interest)
  learner <- ggRandomForests:::.surv_learner(list(rf = m$rf), tau)
  oob <- learner()
  nd  <- learner(survival::veteran[1:5, ])
  expect_length(oob, nrow(m$rf$xvar))
  expect_length(nd, 5L)
  expect_true(all(oob >= 0 & oob <= 1))
  expect_true(all(nd  >= 0 & nd  <= 1))
})

test_that(".default_surv_tau is the median observed survival time", {
  skip_if_not_installed("randomForestSRC")
  m   <- make_mock_cpath()
  tau <- ggRandomForests:::.default_surv_tau(list(rf = m$rf))
  expect_equal(tau, stats::median(survival::veteran$time))
})

## ── v3.3.0 survival routing + classification provenance (real varpro fits) ───
test_that("gg_partial_varpro: scale='surv' via learner, in [0,1], default tau", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  skip_if_not_installed("varPro")
  set.seed(13)
  pbc <- get(utils::data("pbc", package = "randomForestSRC",
                         envir = environment()))
  pbc <- pbc[stats::complete.cases(pbc), ]
  vp  <- varPro::varpro(Surv(days, status) ~ ., pbc, ntree = 60, nvar = 2)

  r <- gg_partial_varpro(object = vp, scale = "surv", time = 1000, nvars = 1)
  expect_equal(attr(r, "provenance")$scale, "surv")
  expect_equal(attr(r, "provenance")$path,  "A")
  expect_true(all(r$continuous$parametric >= 0 &
                  r$continuous$parametric <= 1))
  expect_true(all(is.na(r$continuous$causal)))

  rd <- suppressMessages(gg_partial_varpro(object = vp, scale = "surv",
                                           nvars = 1))
  expect_equal(attr(rd, "provenance")$rmst_tau,
               ggRandomForests:::.default_surv_tau(vp))

  ra <- suppressMessages(gg_partial_varpro(object = vp, nvars = 1))
  expect_equal(attr(ra, "provenance")$scale, "surv")
})

## ── 4.0.0 survival curve clamped to [0, 1] ───────────────────────────────────
## partialpro smooths each case's S(tau) with an unbounded polynomial, so the
## averaged curve overshoots 1 where survival is near 1 (an early horizon).
test_that("gg_partial_varpro: scale='surv' stays in [0,1] near S = 1", {
  skip_on_cran()
  skip_if_not_installed("randomForestSRC")
  skip_if_not_installed("varPro")
  set.seed(7)
  n <- 120
  d <- data.frame(x1 = stats::runif(n), x2 = stats::rnorm(n),
                  x3 = stats::rnorm(n))
  t_ev <- stats::rexp(n, exp(-4 + 2.5 * d$x1))
  cens <- stats::runif(n, 0, 40)
  d$time   <- pmin(t_ev, cens)
  d$status <- as.integer(t_ev <= cens)
  vp  <- varPro::varpro(Surv(time, status) ~ ., d, ntree = 50, nvar = 3)
  ## An early horizon (third event time): nearly every S(tau) is close to 1.
  tau <- sort(unique(d$time[d$status == 1]))[3]
  r <- suppressWarnings(gg_partial_varpro(object = vp, scale = "surv",
                                          time = tau))
  vals <- c(r$continuous$parametric, r$continuous$nonparametric,
            r$categorical[["parametric"]], r$categorical[["nonparametric"]])
  expect_true(length(vals) > 0L)
  expect_true(all(vals >= 0 & vals <= 1))
})

test_that("surv_learner: continuous curve is averaged, then clamped", {
  d <- make_mock_vpro_data()
  ## Shift so some cases, and some column means, sit above 1.
  d$age$yhat.par    <- 0.3 * d$age$yhat.par + 0.95
  d$age$yhat.nonpar <- 0.3 * d$age$yhat.nonpar + 0.95
  d$sex$yhat.par    <- 0.3 * d$sex$yhat.par + 0.95
  dfs <- ggRandomForests:::.build_varpro_dfs(d, nvars = 2, cat_limit = 10,
                                             scale = "surv_learner")
  age <- dfs$continuous[dfs$continuous$name == "age", ]
  cm  <- colMeans(d$age$yhat.par)
  expect_true(any(cm > 1) && any(cm < 1))
  expect_equal(age$parametric, pmin(cm, 1))
  expect_equal(age$nonparametric, pmin(colMeans(d$age$yhat.nonpar), 1))
  ## Not a per-case clamp: that would pull the in-range points down too.
  expect_false(isTRUE(all.equal(age$parametric,
                                colMeans(pmin(d$age$yhat.par, 1)))))
  expect_true(all(is.na(age$causal)))
  ## And the lower bound: shift so some column means sit below 0.
  lo <- make_mock_vpro_data()
  lo$age$yhat.par <- 0.3 * lo$age$yhat.par + 0.05
  lo_age <- ggRandomForests:::.build_varpro_dfs(lo, nvars = 1, cat_limit = 10,
                                                scale = "surv_learner")
  cm_lo <- colMeans(lo$age$yhat.par)
  expect_true(any(cm_lo < 0) && any(cm_lo > 0))
  expect_equal(lo_age$continuous$parametric, pmin(pmax(cm_lo, 0), 1))
  ## The categorical frame is unaveraged, so it clamps per value.
  sex <- dfs$categorical
  expect_equal(sex$parametric, pmin(pmax(as.vector(d$sex$yhat.par), 0), 1))
})

## ── 4.0.0 "prob" anchored at each case's own level ──────────────────────────
## partialpro returns every case at the cohort-mean intercept; "prob" restores
## each case's level from the forest's OOB log-odds before plogis-then-average.
test_that(".anchor_varpro_levels passes each curve through its anchor", {
  d <- make_mock_vpro_data()
  d$age$case <- seq_len(nrow(d$age$yhat.par))
  d$sex$case <- seq_len(nrow(d$sex$yhat.par))
  anchor <- seq(-2, 2, length.out = nrow(d$age$yhat.par))
  out <- ggRandomForests:::.anchor_varpro_levels(d, anchor)
  at_obs <- vapply(seq_along(anchor), function(i) {
    stats::approx(out$age$xvirtual, out$age$yhat.par[i, ], d$age$xorg[i],
                  rule = 2)$y
  }, numeric(1))
  expect_equal(at_obs, anchor)
  ## Shape is kept: each row moves by one constant.
  shift <- out$age$yhat.par - d$age$yhat.par
  expect_equal(apply(shift, 1, stats::sd), rep(0, nrow(shift)))
  expect_equal(out$age$yhat.nonpar - d$age$yhat.nonpar, shift)
  expect_equal(out$age$yhat.causal, d$age$yhat.causal)
  ## Binary variables carry per-case levels already and are left alone.
  expect_identical(out$sex, d$sex)
})

## varPro 3.3.1 returns a case whose local fit failed as an all-NA row. It has
## no level to restore, so it stays NA and colMeans(na.rm = TRUE) leaves it out.
test_that(".anchor_varpro_levels leaves an unavailable case NA", {
  d <- make_mock_vpro_data()
  d$age$case <- seq_len(nrow(d$age$yhat.par))
  d$age$yhat.par[1:3, ] <- NA
  anchor <- seq(-2, 2, length.out = nrow(d$age$yhat.par))
  out <- ggRandomForests:::.anchor_varpro_levels(d, anchor)
  expect_true(all(is.na(out$age$yhat.par[1:3, ])))
  expect_true(all(is.na(out$age$yhat.nonpar[1:3, ])))
  expect_false(anyNA(out$age$yhat.par[-(1:3), ]))
})

test_that("gg_partial_varpro warns when a variable has no available curve", {
  d <- make_mock_vpro_data()
  d$age$yhat.par[]    <- NA
  d$age$yhat.nonpar[] <- NA
  expect_warning(gg_partial_varpro(d, scale = "logodds"),
                 "no available partial curve.*age")
})

test_that("gg_partial_varpro: 'prob' is anchored and tracks the true PD", {
  skip_on_cran()
  skip_if_not_installed("varPro")
  set.seed(3)
  n <- 300
  d <- data.frame(x1 = stats::rnorm(n), x2 = stats::rnorm(n),
                  x3 = stats::rnorm(n))
  ## x2 spreads the cases' levels widely; that is where the swap bites.
  d$y <- factor(stats::rbinom(n, 1, stats::plogis(1.5 * d$x1 + 3 * d$x2)))
  vp  <- varPro::varpro(y ~ ., d, ntree = 100)
  set.seed(1)
  pp  <- varPro::partialpro(vp, xvar.names = "x1")
  r   <- gg_partial_varpro(part_dta = pp, object = vp, scale = "prob")
  expect_true(attr(r, "provenance")$anchored)
  un  <- suppressWarnings(gg_partial_varpro(part_dta = pp, scale = "prob"))
  grid  <- stats::quantile(d$x1, seq(0.05, 0.95, by = 0.1))
  truth <- vapply(grid, function(g) mean(stats::plogis(1.5 * g + 3 * d$x2)),
                  numeric(1))
  err <- function(res) {
    cont <- res$continuous
    mean(abs(stats::approx(cont$variable, cont$parametric, grid,
                           rule = 2)$y - truth))
  }
  expect_lt(err(r), err(un))
  expect_lt(err(r), 0.06)
})

test_that("gg_partial_varpro: 'prob' without object warns and is not anchored", {
  expect_warning(res <- gg_partial_varpro(make_mock_vpro_data(),
                                          scale = "prob"),
                 "cannot restore each case's level")
  expect_false(attr(res, "provenance")$anchored)
})

test_that("gg_partial_varpro: a custom learner in ... is not anchored", {
  skip_on_cran()
  skip_if_not_installed("varPro")
  set.seed(4)
  dat <- data.frame(y = factor(rep(c("a", "b"), 60)),
                    x1 = stats::rnorm(120), x2 = stats::rnorm(120))
  vp  <- varPro::varpro(y ~ ., dat, ntree = 40, nvar = 2)
  lrn <- function(newx) {
    if (missing(newx)) newx <- vp$x
    randomForestSRC::predict.rfsrc(vp$rf, newx, perf.type = "none")$predicted
  }
  r <- suppressMessages(gg_partial_varpro(object = vp, scale = "prob",
                                          nvars = 1, learner = lrn))
  expect_false(attr(r, "provenance")$anchored)
})

test_that("gg_partial_varpro: ignored ... cannot switch anchoring off", {
  skip_on_cran()
  skip_if_not_installed("varPro")
  set.seed(6)
  ## x1 carries real signal, so partialpro() reliably returns it. On a pure
  ## noise outcome it can come back empty (seen on R 4.5), and part_dta = NULL
  ## would then mean "compute it", which is not the path under test.
  x1  <- stats::rnorm(120)
  dat <- data.frame(y = factor(stats::rbinom(120, 1, stats::plogis(2 * x1))),
                    x1 = x1, x2 = stats::rnorm(120))
  vp  <- varPro::varpro(y ~ ., dat, ntree = 40, nvar = 2)
  set.seed(1)
  pp  <- varPro::partialpro(vp, xvar.names = "x1")
  expect_true("x1" %in% names(pp))
  base <- gg_partial_varpro(part_dta = pp, object = vp, scale = "prob")
  ## With part_dta supplied, '...' is reported as ignored, so it must be.
  r <- suppressWarnings(gg_partial_varpro(part_dta = pp, object = vp,
                                          scale = "prob",
                                          learner = function(newx) 0))
  expect_true(attr(r, "provenance")$anchored)
  expect_equal(r$continuous, base$continuous)
})

test_that(".varpro_oob_logodds keeps never-OOB cases via in-bag predictions", {
  skip_on_cran()
  skip_if_not_installed("varPro")
  set.seed(1)
  d  <- data.frame(y = factor(stats::rbinom(200, 1, 0.5)),
                   x1 = stats::rnorm(200), x2 = stats::rnorm(200))
  vp <- varPro::varpro(y ~ ., d, ntree = 5)
  pr <- randomForestSRC::predict.rfsrc(vp$rf, perf.type = "none")
  expect_true(anyNA(pr$predicted.oob))       # the case being tested
  a  <- ggRandomForests:::.varpro_oob_logodds(vp, "1")
  expect_false(anyNA(a))
  ok <- !is.na(pr$predicted.oob[, "1"])
  expect_equal(stats::plogis(a[ok]),
               pmin(pmax(pr$predicted.oob[ok, "1"], 1e-3), 1 - 1e-3))
})

test_that("gg_partial_varpro: precomputed part_dta on 'surv' is not clamped", {
  ## A precomputed part_dta carries only the label; its values may not be on
  ## the S scale at all, so they pass through untouched.
  d    <- make_mock_vpro_data()
  fake <- structure(list(family = "surv", x = data.frame(a = 1),
                         xvar.names = "a", max.tree = 1L,
                         rf = list(time.interest = 1:10)),
                    class = "varpro")
  r <- suppressWarnings(gg_partial_varpro(part_dta = d, object = fake,
                                          scale = "surv", time = 5))
  age <- r$continuous[r$continuous$name == "age", ]
  expect_equal(age$parametric, colMeans(d$age$yhat.par))
})

test_that("gg_partial_varpro: classification provenance records target class", {
  skip_on_cran()
  skip_if_not_installed("varPro")
  set.seed(5)
  dat <- data.frame(y = factor(rep(c("a", "b"), 60)),
                    x1 = rnorm(120), x2 = rnorm(120))
  vp  <- varPro::varpro(y ~ ., dat, ntree = 40, nvar = 2)
  r   <- suppressMessages(
    gg_partial_varpro(object = vp, scale = "prob", nvars = 1))
  expect_equal(attr(r, "provenance")$scale, "prob")
  expect_equal(attr(r, "provenance")$target, "b")
})

## ── C-path (scale = chf; surv now uses the path-A learner) ───────────────────
test_that("gg_partial_varpro: C-path returns gg_partial_varpro class", {
  skip_if_not_installed("randomForestSRC")
  m      <- make_mock_cpath()
  result <- suppressWarnings(
    gg_partial_varpro(object = m$vp, scale = "chf",
                      time = median(m$rf$time.interest))
  )
  expect_s3_class(result, "gg_partial_varpro")
})

test_that("gg_partial_varpro: C-path provenance path='C'", {
  skip_if_not_installed("randomForestSRC")
  m      <- make_mock_cpath()
  result <- suppressWarnings(
    gg_partial_varpro(object = m$vp, scale = "chf",
                      time = median(m$rf$time.interest))
  )
  expect_equal(attr(result, "provenance")$path, "C")
  expect_equal(attr(result, "provenance")$scale, "chf")
})

test_that("gg_partial_varpro: plot C-path returns ggplot", {
  skip_if_not_installed("randomForestSRC")
  m      <- make_mock_cpath(xvar_subset = 1L)
  result <- suppressWarnings(
    gg_partial_varpro(object = m$vp, scale = "chf",
                      time = median(m$rf$time.interest))
  )
  gg <- plot(result)
  expect_s3_class(gg, "ggplot")
})

test_that("gg_partial_varpro: plot C-path honours labels on the facet strips", {
  skip_if_not_installed("ggplot2", "4.0.0")
  # Path-C dispatches via NextMethod() to plot.gg_partial_rfsrc(); this pins
  # that `labels` survives that hand-off instead of evaporating into `...`.
  # xvar_subset = 5L is "age" alone -- continuous-only, so the result is a
  # single ggplot rather than a patchwork of stacked panels.
  skip_if_not_installed("randomForestSRC")
  m      <- make_mock_cpath(xvar_subset = 5L)
  result <- suppressWarnings(
    gg_partial_varpro(object = m$vp, scale = "chf",
                      time = median(m$rf$time.interest))
  )
  gg <- plot(result, labels = c(age = "Patient Age"))
  strips <- as.character(ggplot2::get_strip_labels(gg)$facets$name)
  expect_true("Patient Age" %in% strips)
})

test_that("gg_partial_varpro: C-path 'model' label is attached to the frames", {
  skip_if_not_installed("randomForestSRC")
  # full var set → both continuous (age/karno) and categorical (celltype)
  # frames populate, so the model column is attached to each.
  m      <- make_mock_cpath()
  result <- suppressWarnings(
    gg_partial_varpro(object = m$vp, scale = "chf",
                      time = median(m$rf$time.interest), model = "forestC")
  )
  got_cont <- is.data.frame(result$continuous) &&
    nrow(result$continuous) > 0 && "model" %in% names(result$continuous)
  got_cat  <- is.data.frame(result$categorical) &&
    nrow(result$categorical) > 0 && "model" %in% names(result$categorical)
  expect_true(got_cont || got_cat)
  # at least the populated continuous frame should carry the label
  if (is.data.frame(result$continuous) && nrow(result$continuous) > 0)
    expect_equal(unique(result$continuous$model), "forestC")
})

## ── unreachable xvar.names ──────────────────────────────────────────────────
## varPro::partialpro() keeps only the requested names it finds in
## object$xvar.names. From varPro 3.3.0 it warns and names the rest, so
## gg_partial_varpro() no longer carries a warning of its own. This pins that
## the loss still reaches the caller through the object path.

test_that("gg_partial_varpro: object path warns on unreachable xvar.names", {
  skip_if_not_installed("varPro")
  skip_if_not_installed("randomForestSRC")
  # A real fit, because the ceiling is what's being tested: varpro() screening
  # on mtcars reaches 6 of 10 predictors, so qsec/vs are genuinely unreachable
  # rather than made up. Cheap (~0.3 s).
  set.seed(42)
  vp <- varPro::varpro(mpg ~ ., data = mtcars, ntree = 50)

  unreachable <- setdiff(colnames(vp$x), vp$xvar.names)
  reachable   <- vp$xvar.names

  # Assert the fixture, do not assume it. The split-weight screen is stochastic
  # and colnames(vp$x) is not guaranteed, so both sets could come back empty on
  # a different varPro/rfsrc. An NA reaching `regexp` below would be silent and
  # inverting -- expect_warning(regexp = NA) asserts NO warning, so the test
  # would pass while checking the opposite of what it claims.
  skip_if_not(length(unreachable) >= 1L && !anyNA(unreachable),
              "no unreachable variable on this fit; nothing to drop")
  skip_if_not(length(reachable) >= 2L && !anyNA(reachable),
              "need >= 2 reachable variables")
  reachable <- reachable[1:2]

  # method = "rnd" is required, not cosmetic. varPro::partialpro() grows an
  # isolation forest via isopro(), and isopro()'s default method is "unsupv" --
  # a forest with no y, so rfsrc sends yvar.wt = numeric(0) to the native code
  # and entry.c:184 decrements that zero-length pointer (upstream rfsrc UB;
  # ggRandomForests is pure R).
  #
  # Note this is NOT specific to this test: every gg_partial_varpro(object=)
  # call reaches it. partialpro() computes over all of the fit's topvars, and
  # our nvars argument trims the returned list afterwards, so nvars never
  # reaches partialpro() and cannot avoid the grow. The other live-partialpro
  # blocks in this file are already skip_on_cran()'d, which left this one as
  # the only one running on CRAN -- and so the only one that got reported.
  # Any NEW test calling the object path on CRAN must pass method = "rnd" too.
  # Asserted behavior is unchanged: same warnings, same rows.
  expect_warning(
    gg_partial_varpro(object = vp,
                      xvar.names = c(reachable, unreachable[1]),
                      method = "rnd"),
    regexp = unreachable[1]
  )
  # asking only for reachable variables stays quiet
  expect_no_warning(
    gg_partial_varpro(object = vp, xvar.names = reachable, method = "rnd")
  )
})

## ── chf C-path honors xvar.names ────────────────────────────────────────────
## The C-path routes through gg_partial_rfsrc() rather than partialpro(). It
## used to hardcode xvar.names = object$xvar.names and never see '...', so a
## requested subset was ignored and every reachable variable was computed --
## the inverse of the partialpro drop above.

test_that("gg_partial_varpro: chf C-path honours a requested xvar.names", {
  skip_on_cran()                      # varpro fit + rfsrc partial (~10 s)
  skip_if_not_installed("varPro")
  skip_if_not_installed("randomForestSRC")
  set.seed(42)
  pbc <- get(utils::data("pbc", package = "randomForestSRC",
                         envir = environment()))
  pbc <- pbc[stats::complete.cases(pbc), ]
  vp  <- varPro::varpro(Surv(days, status) ~ ., pbc, ntree = 30)
  skip_if_not(length(vp$xvar.names) > 2, "need >2 reachable variables")

  want <- vp$xvar.names[1]
  pd <- gg_partial_varpro(object = vp, scale = "chf", xvar.names = want)
  got <- unique(c(pd$continuous$name, pd$categorical$name))
  expect_setequal(got, want)

  # default (no xvar.names) still computes the full reachable set
  pd_all <- gg_partial_varpro(object = vp, scale = "chf")
  got_all <- unique(c(pd_all$continuous$name, pd_all$categorical$name))
  expect_gt(length(got_all), length(want))
})

test_that("gg_partial_varpro: chf C-path warns on partialpro-only dots", {
  # 'cut' is a partialpro UVT knob; it means nothing on the rfsrc C-path, and
  # gg_partial_rfsrc() has no '...' to absorb it. Warn rather than error.
  fake <- structure(
    list(family = "surv", xvar.names = c("age", "bili"),
         x = matrix(0, 2, 2),
         rf = structure(list(time.interest = c(1, 2)), class = "rfsrc")),
    class = "varpro")
  expect_warning(
    ggRandomForests:::.warn_varpro_cpath_dots(list(cut = 0.5, nsmp = 10)),
    regexp = "cut|ignored"
  )
  # xvar.names is honored, not ignored -- it must not trigger the warning
  expect_no_warning(
    ggRandomForests:::.warn_varpro_cpath_dots(list(xvar.names = "age"))
  )
  expect_no_warning(
    ggRandomForests:::.warn_varpro_cpath_dots(list())
  )
})

test_that(".warn_varpro_cpath_dots: unnamed dots are reported, not swallowed", {
  # An unnamed positional argument reaching the chf path is still an argument
  # we ignore. A guard against silent drops must not silently drop.
  expect_warning(
    ggRandomForests:::.warn_varpro_cpath_dots(list(0.5)),
    regexp = "unnamed"
  )
  # mixed named + unnamed: both are surfaced
  expect_warning(
    ggRandomForests:::.warn_varpro_cpath_dots(list(0.5, cut = 1)),
    regexp = "cut"
  )
  expect_warning(
    ggRandomForests:::.warn_varpro_cpath_dots(list(0.5, cut = 1)),
    regexp = "unnamed"
  )
  # xvar.names alone is honored on this path, so it is not "ignored"
  expect_no_warning(
    ggRandomForests:::.warn_varpro_cpath_dots(list(xvar.names = "age"))
  )
  expect_no_warning(ggRandomForests:::.warn_varpro_cpath_dots(list()))
})

test_that("gg_partial_varpro: chf xvar.names extraction is an exact match", {
  # `$` partial-matches on a list, so a dots argument merely starting with
  # "xvar.names" must not be taken as the variable request.
  fake_dots <- list(xvar.names.bogus = "qsec")
  expect_null(fake_dots[["xvar.names"]])
  expect_identical(fake_dots$xvar.names, "qsec")   # documents why [[ is required
})

## ── Ordering: name is a factor in importance order, and nvars slices AFTER ──
## ranking rather than before (Task 3: the nvars bug fix).

make_mock_part_dta <- function(names_vec, n_obs = 20, n_pts = 12) {
  out <- lapply(names_vec, function(nm) {
    list(xvirtual    = seq_len(n_pts),
         xorg        = sample(seq_len(n_pts), n_obs, replace = TRUE),
         yhat.par    = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
         yhat.nonpar = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
         yhat.causal = matrix(rnorm(n_obs * n_pts), nrow = n_obs))
  })
  names(out) <- names_vec
  out
}

test_that("name is a factor so facet order is not alphabetical", {
  set.seed(42)
  pd <- make_mock_part_dta(c("vis", "age", "bpd"))
  res <- suppressWarnings(gg_partial_varpro(pd, cat_limit = 5))
  expect_s3_class(res$continuous$name, "factor")
  expect_equal(levels(res$continuous$name), c("vis", "age", "bpd"))
})

test_that("nvars selects the top n by importance, not the first n", {
  set.seed(42)
  pd <- make_mock_part_dta(c("age", "bpd", "vis"))
  fake <- structure(list(family = "class"), class = "varpro")
  local_mocked_bindings(get.topvars = function(...) c("vis", "bpd", "age"),
                        .package = "varPro")
  res <- gg_partial_varpro(pd, object = fake, scale = "logodds",
                           nvars = 2, cat_limit = 5)
  # Ranked order is vis, bpd, age -- so the top 2 are vis and bpd, NOT age/bpd.
  expect_setequal(levels(droplevels(res$continuous$name)), c("vis", "bpd"))
  expect_false("age" %in% as.character(res$continuous$name))
})

test_that("no object leaves part_dta list order intact", {
  set.seed(42)
  pd <- make_mock_part_dta(c("zulu", "alpha", "mike"))
  res <- suppressWarnings(gg_partial_varpro(pd, cat_limit = 5))
  expect_equal(levels(res$continuous$name), c("zulu", "alpha", "mike"))
})

test_that("an unnamed part_dta is rejected, not silently accepted", {
  set.seed(42)
  pd <- make_mock_part_dta(c("age", "bpd", "vis"))
  names(pd) <- NULL
  expect_error(gg_partial_varpro(pd, cat_limit = 5), "must be a named list")
})

test_that("a part_dta with a blank or NA name is rejected", {
  set.seed(42)
  pd <- make_mock_part_dta(c("age", "bpd"))
  names(pd) <- c("age", "")
  expect_error(gg_partial_varpro(pd, cat_limit = 5), "must be a named list")
  names(pd) <- c("age", NA_character_)
  expect_error(gg_partial_varpro(pd, cat_limit = 5), "must be a named list")
})

test_that("duplicate names in part_dta do not crash factor(levels=)", {
  # Regression test: lvls used to be names(part_dta)[seq_len(nvars)] without
  # unique(), so a duplicated name fed a duplicated 'levels=' to factor() and
  # errored "factor level [2] is duplicated" instead of just collapsing the
  # duplicate into a single facet.
  set.seed(42)
  pd <- make_mock_part_dta(c("age", "age", "bpd"))
  res <- suppressWarnings(gg_partial_varpro(pd, cat_limit = 5))
  expect_s3_class(res$continuous$name, "factor")
  expect_equal(levels(res$continuous$name), c("age", "bpd"))
})

test_that("a zero-length part_dta does not crash on seq(nvars)", {
  # Regression test: seq(0) is c(1, 0), not integer(0), so the
  # nvars <- min(nvars, length(part_dta)) clamp made an empty part_dta reach
  # part_dta[[1]] and error "subscript out of bounds". seq_len(0) is
  # integer(0), so the loop simply does not run.
  res <- suppressWarnings(gg_partial_varpro(part_dta = list()))
  expect_equal(nrow(res$continuous), 0L)
  expect_equal(nrow(res$categorical), 0L)
})

## ── Audible fallback when 'auto' cannot resolve a scale (Task 4) ────────────

test_that("auto scale warns when no fit is available to resolve it", {
  set.seed(42)
  pd <- make_mock_part_dta(c("age", "bpd"))
  expect_warning(gg_partial_varpro(pd, cat_limit = 5),
                 "scale could not be resolved")
})

test_that("an explicit scale does not warn", {
  set.seed(42)
  pd <- make_mock_part_dta(c("age", "bpd"))
  expect_no_warning(gg_partial_varpro(pd, scale = "logodds", cat_limit = 5))
})

test_that("a classification fit resolves auto to prob without warning", {
  fake <- structure(list(family = "class"), class = "varpro")
  expect_no_warning(sc <- .resolve_varpro_scale("auto", fake$family))
  expect_equal(sc, "prob")
})

test_that("the prob scale labels the y axis P(Y = target)", {
  prov <- list(scale = "prob", target = "1")
  expect_equal(.partial_varpro_ylabel(prov), "P(Y = 1)")
})

test_that("an unresolved scale still labels the y axis Partial Effect", {
  expect_equal(.partial_varpro_ylabel(list(scale = "generic")), "Partial Effect")
})

## ── labels = on facet strips (Task 5) ────────────────────────────────────────

test_that("labels rename facet strips without touching the data", {
  skip_if_not_installed("ggplot2", "4.0.0")
  set.seed(42)
  pd  <- make_mock_part_dta(c("bpd", "vis"))
  res <- gg_partial_varpro(pd, scale = "logodds", cat_limit = 5)
  p   <- plot(res, labels = c(bpd = "BP Diastole", vis = "VIS"))

  # ggplot_build()$layout$layout carries the RAW facet values (labellers are
  # applied at render time, not at build time), so the labelled strip text is
  # read via ggplot2::get_strip_labels(), which drives the same
  # format_strip_labels()/labeller path used to draw the strips.
  strips <- ggplot2::get_strip_labels(p)$facets$name
  expect_true("BP Diastole" %in% as.character(strips))

  # The object itself must still carry raw names.
  expect_true("bpd" %in% as.character(res$continuous$name))
})

test_that("an unlabelled variable keeps its raw name", {
  skip_if_not_installed("ggplot2", "4.0.0")
  set.seed(42)
  pd  <- make_mock_part_dta(c("bpd", "vis"))
  res <- gg_partial_varpro(pd, scale = "logodds", cat_limit = 5)
  p   <- plot(res, labels = c(bpd = "BP Diastole"))
  strips <- as.character(ggplot2::get_strip_labels(p)$facets$name)
  expect_true(all(c("BP Diastole", "vis") %in% strips))
})

test_that("labels = NULL reproduces the unlabelled plot", {
  skip_if_not_installed("ggplot2", "4.0.0")
  set.seed(42)
  pd  <- make_mock_part_dta(c("bpd", "vis"))
  res <- gg_partial_varpro(pd, scale = "logodds", cat_limit = 5)
  a <- ggplot2::get_strip_labels(plot(res))$facets$name
  b <- ggplot2::get_strip_labels(plot(res, labels = NULL))$facets$name
  expect_equal(as.character(a), as.character(b))
})

test_that("the deprecated shim forwards labels identically", {
  skip_if_not_installed("ggplot2", "4.0.0")
  set.seed(42)
  pd  <- make_mock_part_dta(c("bpd", "vis"))
  res <- gg_partial_varpro(pd, scale = "logodds", cat_limit = 5)
  shim <- res
  class(shim) <- c("gg_partialpro", "list")
  p <- plot(shim, labels = c(bpd = "BP Diastole"))
  strips <- as.character(ggplot2::get_strip_labels(p)$facets$name)
  expect_true("BP Diastole" %in% strips)
})

test_that("autoplot.gg_partialpro forwards labels through '...'", {
  skip_if_not_installed("ggplot2", "4.0.0")
  # autoplot.gg_partialpro() has no 'labels' formal of its own -- it takes
  # only (object, ...) and re-dispatches to autoplot.gg_partial_varpro(),
  # which forwards '...' to plot(). This pins that the forwarding actually
  # reaches the facet strips rather than silently landing nowhere.
  set.seed(42)
  pd   <- make_mock_part_dta(c("bpd", "vis"))
  res  <- gg_partial_varpro(pd, scale = "logodds", cat_limit = 5)
  shim <- res
  class(shim) <- c("gg_partialpro", "list")
  p <- ggplot2::autoplot(shim, labels = c(bpd = "BP Diastole"))
  strips <- as.character(ggplot2::get_strip_labels(p)$facets$name)
  expect_true("BP Diastole" %in% strips)
})

## ── plot(): which, panels, marks and palette ─────────────────────────────────
## Two continuous variables plus the categorical one, so the panels route has
## something to lay out and `which` has both frames to choose between.
make_mock_vpro_two_cont <- function(n_obs = 30, n_pts = 15) {
  set.seed(42)
  cont <- function() {
    list(
      xvirtual    = seq(30, 80, length.out = n_pts),
      xorg        = sample(seq(30, 80, by = 5), n_obs, replace = TRUE),
      yhat.par    = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
      yhat.nonpar = matrix(rnorm(n_obs * n_pts), nrow = n_obs),
      yhat.causal = matrix(rnorm(n_obs * n_pts), nrow = n_obs)
    )
  }
  list(age = cont(), bmi = cont(), sex = list(
    xvirtual    = c(0, 1),
    xorg        = sample(c(0, 1), n_obs, replace = TRUE),
    yhat.par    = matrix(rnorm(n_obs * 2), nrow = n_obs),
    yhat.nonpar = matrix(rnorm(n_obs * 2), nrow = n_obs),
    yhat.causal = matrix(rnorm(n_obs * 2), nrow = n_obs)
  ))
}

test_that("plot.gg_partial_varpro: panels = NULL is the unchanged facet route", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  p <- plot(pp, which = "continuous")
  expect_s3_class(p, "ggplot")
  expect_false(inherits(p, "patchwork"))
  ## One facet layer, and it is the free_x wrap this method has always drawn.
  expect_s3_class(p$facet, "FacetWrap")
  expect_true(p$facet$params$free$x)
})

test_that("plot.gg_partial_varpro: which returns a bare ggplot per frame", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  ## Default keeps the historical patchwork when both frames are populated.
  expect_true(inherits(plot(pp), "patchwork"))
  for (w in c("continuous", "categorical")) {
    p <- plot(pp, which = w)
    expect_s3_class(p, "ggplot")
    expect_false(inherits(p, "patchwork"))
  }
})

test_that("plot.gg_partial_varpro: panels lays out one panel per row", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  spec <- data.frame(name = c("age", "bmi"), xlab = c("Age (y)", "BMI"),
                     xmin = 30, xmax = 80, xby = 10,
                     stringsAsFactors = FALSE)
  p <- plot(pp, type = "parametric", panels = spec)
  expect_true(inherits(p, "patchwork"))
  expect_equal(length(p), nrow(spec))
  ## Titles come from the spec, in row order.
  expect_equal(vapply(seq_along(p), function(i) p[[i]]$labels$x,
                      character(1)),
               spec$xlab)
})

test_that("plot.gg_partial_varpro: panels selects a subset, in row order", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  spec <- data.frame(name = "bmi", stringsAsFactors = FALSE)
  p <- plot(pp, type = "parametric", panels = spec)
  ## A single row yields a one-panel patchwork, not the two-variable facet.
  expect_true(inherits(p, "patchwork"))
  expect_equal(length(p), 1L)
  expect_equal(p[[1]]$labels$x, "bmi")
})

test_that("plot.gg_partial_varpro: panels names an absent variable → stop", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  expect_error(
    plot(pp, panels = data.frame(name = "nope", stringsAsFactors = FALSE)),
    regexp = "nope"
  )
})

test_that("plot.gg_partial_varpro: panels needs a data frame with 'name'", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  expect_error(plot(pp, panels = "age"), regexp = "data frame")
  expect_error(plot(pp, panels = data.frame(v = 1)), regexp = "'name' column")
  expect_error(plot(pp, panels = data.frame(name = character(0))),
               regexp = "no rows")
})

test_that("plot.gg_partial_varpro: panels with only 'name' still renders", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  spec <- data.frame(name = c("age", "bmi"), stringsAsFactors = FALSE)
  p <- plot(pp, type = "parametric", panels = spec)
  expect_silent(invisible(ggplot2::ggplot_build(p[[1]])))
})

test_that("plot.gg_partial_varpro: palette reaches the built colours", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  cols <- function(p) unique(ggplot2::ggplot_build(p)$data[[1]]$colour)
  default <- cols(plot(pp, which = "continuous", type = "parametric"))
  brewed  <- cols(plot(pp, which = "continuous", type = "parametric",
                       palette = "Set1"))
  expect_false(identical(default, brewed))
  expect_true("#E41A1C" %in% brewed)   # Set1's first colour
})

test_that("plot.gg_partial_varpro: points and linewidth reach the layers", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  p <- plot(pp, which = "continuous", type = "parametric",
            points = TRUE, point_size = 0.6, linewidth = 1.4)
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPoint" %in% geoms)
  expect_true("GeomLine"  %in% geoms)
  pt <- p$layers[[which(geoms == "GeomPoint")[1]]]
  ln <- p$layers[[which(geoms == "GeomLine")[1]]]
  expect_equal(pt$aes_params$size, 0.6)
  expect_equal(ln$aes_params$linewidth, 1.4)
})

test_that("plot.gg_partial_varpro: smooth replaces the line, not adds to it", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  p <- plot(pp, which = "continuous", type = "parametric", smooth = TRUE)
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomSmooth" %in% geoms)
  expect_false("GeomLine" %in% geoms)
})

test_that("plot.gg_partial_varpro: panels share one y range", {
  set.seed(42)
  n <- 30
  np <- 15
  cont <- function(m) {
    list(
      xvirtual    = seq(30, 80, length.out = np),
      xorg        = sample(seq(30, 80, by = 5), n, replace = TRUE),
      yhat.par    = matrix(rnorm(n * np, mean = m), nrow = n),
      yhat.nonpar = matrix(rnorm(n * np), nrow = n),
      yhat.causal = matrix(rnorm(n * np), nrow = n)
    )
  }
  ## Deliberately offset so free y would be visibly different.
  pp <- suppressWarnings(
    gg_partial_varpro(list(age = cont(0), bmi = cont(3)), scale = "logodds"))
  p <- plot(pp, type = "parametric",
            panels = data.frame(name = c("age", "bmi"),
                                stringsAsFactors = FALSE))
  ## p[[i]] is the per-panel accessor: $patches$plots holds only the first
  ## n-1 plots, so comparing p[[1]] against $patches$plots[[1]] compares a
  ## plot with itself and passes even when y is free.
  yr <- lapply(seq_along(p), function(i) {
    ggplot2::ggplot_build(p[[i]])$layout$panel_params[[1]]$y.range
  })
  expect_length(yr, 2L)
  expect_equal(yr[[1]], yr[[2]])
  ## And the shared range must span BOTH panels' data, not just one.
  expect_gt(diff(yr[[1]]), 3)
})

## ── complement and the unused-dots guard ────────────────────────────────────
test_that("plot.gg_partial_varpro: complement plots 1 - p and relabels", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "prob"))
  y <- function(p) ggplot2::ggplot_build(p)$data[[1]]$y
  base <- plot(pp, which = "continuous", type = "parametric")
  comp <- plot(pp, which = "continuous", type = "parametric",
               complement = TRUE)
  expect_equal(y(comp), 1 - y(base))
  expect_match(comp$labels$y, "^1 - ")
  expect_false(grepl("^1 - ", base$labels$y))
})

test_that("plot.gg_partial_varpro: complement reaches the panels route too", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "prob"))
  spec <- data.frame(name = c("age", "bmi"), stringsAsFactors = FALSE)
  p <- plot(pp, type = "parametric", panels = spec, complement = TRUE)
  ## Every panel is complemented, and the shared y stays inside [0, 1].
  yr <- range(unlist(lapply(seq_along(p), function(i) {
    ggplot2::ggplot_build(p[[i]])$data[[1]]$y
  })))
  expect_gte(yr[1], 0)
  expect_lte(yr[2], 1)
})

test_that("plot.gg_partial_varpro: complement off a probability scale → stop", {
  for (sc in c("logodds", "odds", "mortality")) {
    pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                             scale = sc))
    expect_error(plot(pp, complement = TRUE), regexp = "probability scale")
  }
})

test_that("plot.gg_partial_varpro: unused '...' warns and names them", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  ## A misspelling that would otherwise be discarded without a word.
  expect_warning(plot(pp, panls = data.frame(name = "age")),
                 regexp = "panls")
  expect_warning(plot(pp, nonsense = 1, other = 2), regexp = "2 argument")
  ## The supported spellings bind to formals and must stay silent.
  expect_silent(plot(pp, which = "continuous", points = TRUE))
})

## ── ylim and the monochrome palette ─────────────────────────────────────────
test_that("plot.gg_partial_varpro: ylim pins the shared range on both routes", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "prob"))
  yr <- function(q) ggplot2::ggplot_build(q)$layout$panel_params[[1]]$y.range

  ## Facet route.
  f <- plot(pp, which = "continuous", type = "parametric", ylim = c(0, 1))
  expect_lte(yr(f)[1], 0)
  expect_gte(yr(f)[2], 1)

  ## Panels route: every panel takes it, and the per-panel x survives.
  spec <- data.frame(name = c("age", "bmi"), xmin = 30, xmax = 100, xby = 10,
                     stringsAsFactors = FALSE)
  p <- plot(pp, type = "parametric", panels = spec, ylim = c(0, 1))
  for (i in seq_along(p)) {
    expect_lte(yr(p[[i]])[1], 0)
    expect_gte(yr(p[[i]])[2], 1)
    ## xmax = 100 is beyond the data (30..80); it must still be honoured.
    expect_gte(ggplot2::ggplot_build(p[[i]])$layout$panel_params[[1]]$x.range[2],
               100)
  }
})

test_that("plot.gg_partial_varpro: palette = 'black' gives a mono scale", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  cols <- function(pal) {
    unique(ggplot2::ggplot_build(
      plot(pp, which = "continuous", type = "parametric", palette = pal)
    )$data[[1]]$colour)
  }
  expect_equal(cols("black"), "black")
  expect_equal(cols("mono"), "black")
  expect_equal(cols("grey"), "grey30")
  expect_equal(cols("gray"), "grey30")
  ## A real brewer name still routes to the brewer scale.
  expect_true("#E41A1C" %in% cols("Set1"))
})

test_that("plot.gg_partial_varpro: mono palette reaches the categorical fill", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  p <- plot(pp, which = "categorical", type = "parametric", palette = "black")
  expect_equal(unique(ggplot2::ggplot_build(p)$data[[1]]$fill), "black")
})

test_that("plot.gg_partial_varpro: factor scale columns coerce by label", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  ## as.numeric() on a factor yields integer CODES: factor(c(30, 80)) would
  ## become 1, 2 and draw the panel on an axis nobody asked for.
  spec <- data.frame(name = c("age", "bmi"),
                     xmin = factor(c(30, 30)), xmax = factor(c(80, 80)),
                     stringsAsFactors = FALSE)
  p <- plot(pp, type = "parametric", panels = spec)
  xr <- ggplot2::ggplot_build(p[[1]])$layout$panel_params[[1]]$x.range
  expect_gte(xr[2], 80)   # not 2
})

test_that("plot.gg_partial_varpro: non-numeric scale column → stop", {
  pp <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                           scale = "logodds"))
  spec <- data.frame(name = "age", xmin = "wide", stringsAsFactors = FALSE)
  expect_error(plot(pp, type = "parametric", panels = spec),
               regexp = "must be numeric")
})

## ── scale = "prob_typical": averaging order ─────────────────────────────────
test_that("gg_partial_varpro: prob_typical is plogis(mean), prob is mean(plogis)", {
  set.seed(5)
  n <- 200
  np <- 12
  grid <- seq(25, 85, length.out = np)
  ## Wide per-subject spread, so Jensen has something to bite on.
  z <- sapply(grid, function(x) rnorm(n, mean = -2 + 0.06 * x, sd = 4.5))
  md <- list(bpd = list(xvirtual = grid, xorg = runif(n, 25, 85),
                        yhat.par = z, yhat.nonpar = z,
                        yhat.causal = matrix(rnorm(n * np), nrow = n)))

  a <- suppressWarnings(gg_partial_varpro(md, scale = "prob"))$continuous
  b <- suppressWarnings(gg_partial_varpro(md, scale = "prob_typical"))$continuous

  expect_equal(a$parametric, as.numeric(colMeans(stats::plogis(z))))
  expect_equal(b$parametric, as.numeric(stats::plogis(colMeans(z))))

  ## Jensen: prob is pulled TOWARD 0.5 relative to prob_typical, both ends.
  hi <- b$parametric > 0.5
  expect_true(all(a$parametric[hi] < b$parametric[hi]))
  expect_true(all(a$parametric[!hi] > b$parametric[!hi]))

  ## Both stay in [0, 1].
  expect_true(all(a$parametric >= 0 & a$parametric <= 1))
  expect_true(all(b$parametric >= 0 & b$parametric <= 1))
})

test_that("gg_partial_varpro: prob_typical is bounded, and drops causal", {
  o <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                          scale = "prob_typical"))
  expect_true(all(is.na(o$continuous$causal)))
  expect_equal(attr(o, "provenance")$scale, "prob_typical")
})

test_that("gg_partial_varpro: the two scales agree on the categorical frame", {
  ## No averaging happens there, so there is no order to choose.
  md <- make_mock_vpro_data()
  a <- suppressWarnings(gg_partial_varpro(md, scale = "prob"))$categorical
  b <- suppressWarnings(gg_partial_varpro(md, scale = "prob_typical"))$categorical
  expect_equal(a$parametric, b$parametric)
})

test_that("plot.gg_partial_varpro: prob_typical labels the axis and takes complement", {
  o <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                          scale = "prob_typical"))
  p <- plot(o, which = "continuous", type = "parametric")
  expect_match(p$labels$y, "typical subject")
  q <- plot(o, which = "continuous", type = "parametric", complement = TRUE)
  expect_match(q$labels$y, "^1 - ")
})

test_that("plot.gg_partial_varpro: complement error names every valid scale", {
  o <- suppressWarnings(gg_partial_varpro(make_mock_vpro_two_cont(),
                                          scale = "logodds"))
  msg <- tryCatch(plot(o, complement = TRUE),
                  error = function(e) conditionMessage(e))
  ## The guard accepts three scales; a message listing a subset sends the
  ## caller to the wrong estimand.
  for (sc in c("prob", "prob_typical", "surv")) {
    expect_match(msg, sc, fixed = TRUE)
  }
})
