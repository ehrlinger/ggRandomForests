# testthat for gg_vimp function

test_that("gg_vimp classifications", {
  skip_on_cran()
  set.seed(20260817L)
  ## Load the cached forest
  data(iris, package = "datasets")
  rfsrc_iris <- randomForestSRC::rfsrc(
    Species ~ .,
    data = iris,
    importance = TRUE,
    tree.err = TRUE
  )
  # Test the cached forest type
  expect_s3_class(rfsrc_iris, "rfsrc")

  # Test the forest family
  expect_equal(rfsrc_iris$family, "class")

  ## Create the correct gg_error object
  gg_dta <- gg_vimp(rfsrc_iris)

  # Test object type
  expect_s3_class(gg_dta, "gg_vimp")

  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")

  # Grab only one class... by number.
  gg_dta <- gg_vimp(rfsrc_iris, which.outcome = 2)

  # Test object type
  expect_s3_class(gg_dta, "gg_vimp")
  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")
  # Grab only one class... by number - for the overall model.
  gg_dta <- gg_vimp(rfsrc_iris, which.outcome = 0)

  # Test object type
  expect_s3_class(gg_dta, "gg_vimp")
  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")
  # Grab only one class... by name - for the overall model.
  gg_dta <- gg_vimp(rfsrc_iris, which.outcome = "all")

  # Test object type
  expect_s3_class(gg_dta, "gg_vimp")
  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")
  # Grab only one class... by name - for the overall model.
  gg_dta <- gg_vimp(rfsrc_iris, which.outcome = "setosa")

  # Test object type
  expect_s3_class(gg_dta, "gg_vimp")
  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")

  # Grab only one class... by name - that doesn't exist.
  expect_error(gg_vimp(rfsrc_iris, which.outcome = "nothing special"))

  # Grab only one class... by number - that doesn't exist.
  expect_error(gg_vimp(rfsrc_iris, which.outcome = 200))

  ## Single class/
  iris2 <- iris
  iris2$spec <- factor(as.character(iris2$Species) == "setosa")
  iris2 <- iris2[, -which(colnames(iris2) == "Species")]

  rf <- randomForestSRC::rfsrc(spec ~ ., iris2, importance = TRUE)

  gg_dta <- gg_vimp(rf)

  expect_s3_class(gg_dta, "gg_vimp")

  # Test passing in the wrong object
  expect_error(gg_vimp(gg_dta))
  expect_error(gg_vimp.rfsrc(gg_dta))

  ## RandomForest case
  rf_iris <- randomForest::randomForest(Species ~ .,
                                        data = iris)

  gg_dta <- gg_vimp(rf_iris)

  expect_s3_class(gg_dta, "gg_vimp")

  rf_iris_noimp <- randomForest::randomForest(Species ~ .,
                                              data = iris,
                                              importance = FALSE)
  rf_iris_noimp$importance <- NULL
  expect_warning(gg_dta <- gg_vimp(rf_iris_noimp))
  expect_s3_class(gg_dta, "gg_vimp")

  # Test passing in the wrong object
  expect_error(gg_vimp(gg_dta))
  expect_error(gg_vimp.rfsrc(gg_dta))


  gg_dta <- gg_vimp(rf_iris, which.outcome = 1)

  expect_s3_class(gg_dta, "gg_vimp")


  expect_s3_class(gg_dta, "gg_vimp")
  # Test passing in the wrong object
  expect_error(gg_vimp(gg_dta))
  expect_error(gg_vimp.rfsrc(gg_dta))
  gg_dta <- gg_vimp(rf_iris, which.outcome = NULL)
})

test_that("gg_vimp randomForest which.outcome maps to the right column", {
  skip_on_cran()
  data(iris, package = "datasets")
  set.seed(1)
  rf_iris <- randomForest::randomForest(Species ~ .,
                                        data = iris,
                                        importance = TRUE)

  # randomForest's importance matrix leads with the per-class columns, so
  # which.outcome = 0 must reach MeanDecreaseAccuracy, not column 1 (setosa).
  overall <- sort(rf_iris$importance[, "MeanDecreaseAccuracy"],
                  decreasing = TRUE)
  gg_dta <- gg_vimp(rf_iris, which.outcome = 0)

  expect_equal(gg_dta$vimp, unname(overall))
  expect_equal(as.character(gg_dta$vars), names(overall))

  # which.outcome = k stays class k, counting from the first class.
  for (k in seq_len(3)) {
    class_k <- sort(rf_iris$importance[, levels(iris$Species)[k]],
                    decreasing = TRUE)
    gg_k <- gg_vimp(rf_iris, which.outcome = k)

    expect_equal(gg_k$vimp, unname(class_k))
    expect_equal(as.character(gg_k$vars), names(class_k))
  }

  # Naming a class must agree with the equivalent index.
  expect_equal(gg_vimp(rf_iris, which.outcome = "setosa")$vimp,
               gg_vimp(rf_iris, which.outcome = 1)$vimp)

  # Three classes, so 0:3 is the valid range.
  expect_error(gg_vimp(rf_iris, which.outcome = 4))
  expect_error(gg_vimp(rf_iris, which.outcome = -1))
})

test_that("gg_vimp which.outcome names the measure in set", {
  skip_on_cran()
  data(iris, package = "datasets")
  set.seed(1)

  # Selecting one measure must name it in `set`, the way the unfiltered
  # pivot already does -- not report the literal "vimp".
  rfsrc_iris <- randomForestSRC::rfsrc(Species ~ .,
                                       data = iris,
                                       importance = TRUE)

  expect_equal(unique(gg_vimp(rfsrc_iris, which.outcome = 0)$set), "all")
  expect_equal(unique(gg_vimp(rfsrc_iris, which.outcome = 2)$set), "versicolor")
  expect_equal(unique(gg_vimp(rfsrc_iris, which.outcome = "setosa")$set),
               "setosa")
  expect_equal(unique(gg_vimp(rfsrc_iris, which.outcome = "all")$set), "all")

  rf_iris <- randomForest::randomForest(Species ~ .,
                                        data = iris,
                                        importance = TRUE)

  expect_equal(unique(gg_vimp(rf_iris, which.outcome = 0)$set),
               "MeanDecreaseAccuracy")
  expect_equal(unique(gg_vimp(rf_iris, which.outcome = 1)$set), "setosa")
  expect_equal(unique(gg_vimp(rf_iris, which.outcome = "virginica")$set),
               "virginica")

  # Naming the measure must not disturb the values it labels.
  expect_equal(gg_vimp(rf_iris, which.outcome = 0)$vimp,
               unname(sort(rf_iris$importance[, "MeanDecreaseAccuracy"],
                           decreasing = TRUE)))
})


test_that("gg_vimp survival", {
  skip_on_cran()
  set.seed(20260817L)
  # Shared with the roxygen examples; see inst/examples/pbc-setup.R. That file
  # passes envir = environment() to data(), which is what lets it be sourced
  # into a scoped environment here instead of writing pbc to .GlobalEnv.
  setup <- new.env()
  sys.source(
    system.file("examples", "pbc-setup.R", package = "ggRandomForests"),
    envir = setup
  )
  pbc <- setup$pbc

  cat("pbc: rfsrc\n")
  dta_train <- setup$dta_train
  pbc_test <- setup$pbc_test

  rfsrc_pbc <- randomForestSRC::rfsrc(
    Surv(years, status) ~ .,
    dta_train,
    nsplit = 10,
    na.action = "na.impute",
    importance = TRUE,
    tree.err = TRUE
  )
  # Test the cached forest type
  expect_s3_class(rfsrc_pbc, "rfsrc")

  ## Create the correct gg_error object
  gg_dta <- gg_vimp(rfsrc_pbc)

  # Test object type
  expect_s3_class(gg_dta, "gg_vimp")

  # Test varselect is the same
  expect_equal(gg_dta$vimp, as.vector(sort(rfsrc_pbc$importance, decreasing =
                                             TRUE)))

  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")

  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta, nvar = 5)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")

  expect_s3_class(plot(gg_dta, relative = TRUE), "ggplot")

  # Test cutting the size down
  expect_s3_class(gg_dta <- gg_vimp(rfsrc_pbc, nvar = 10), "gg_vimp")
  expect_equal(nrow(gg_dta), 10)
  expect_s3_class(plot(gg_dta), "ggplot")

  # Test the relative vimp output and plotting
  expect_s3_class(
    gg_dta <- gg_vimp(rfsrc_pbc, relative = TRUE),
    "gg_vimp"
  )
  expect_s3_class(plot(gg_dta), "ggplot")

  expect_s3_class(
    gg_dta <- gg_vimp(rfsrc_pbc, nvar = 10, relative = TRUE),
    "gg_vimp"
  )
  expect_s3_class(plot(gg_dta), "ggplot")

  # Test importance calculations.
  # If the forest does not have importance
  rfsrc_pbc$importance <- NULL
  expect_warning(gg_dta <- gg_vimp(rfsrc_pbc))
  expect_s3_class(gg_dta, "gg_vimp")
  expect_s3_class(plot(gg_dta), "ggplot")

})

test_that("gg_vimp regression", {
  skip_on_cran()
  set.seed(20260817L)
  ## Load the cached forest
  data(Boston, package = "MASS")
  boston <- Boston
  boston$chas <- as.logical(boston$chas)

  rfsrc_boston <- randomForestSRC::rfsrc(medv ~ ., data = boston,
                                         importance = TRUE)
  # Test the cached forest type
  expect_s3_class(rfsrc_boston, "rfsrc")

  ## Create the correct gg_error object
  gg_dta <- gg_vimp(rfsrc_boston)

  # Test object type
  expect_s3_class(gg_dta, "gg_vimp")

  # Test varselect is the same
  expect_equal(gg_dta$vimp, as.vector(sort(rfsrc_boston$importance, decreasing =
                                             TRUE)))

  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")
  ## Test plotting the gg_error object
  gg_plt <- plot(gg_dta, relative = TRUE)

  # Test return is s ggplot object
  expect_s3_class(gg_plt, "ggplot")


  cls <- sapply(Boston, class)
  #
  lbls <-
    #crim
    c(
      "Crime rate by town.",
      # zn
      "Proportion of residential land zoned for lots over 25,000 sq.ft.",
      # indus
      "Proportion of non-retail business acres per town.",
      # chas
      "Charles River (tract bounds river).",
      # nox
      "Nitrogen oxides concentration (10 ppm).",
      # rm
      "Number of rooms per dwelling.",
      # age
      "Proportion of units built prior to 1940.",
      # dis
      "Distances to Boston employment center.",
      # rad
      "Accessibility to highways.",
      # tax
      "Property-tax rate per $10,000.",
      # ptratio
      "Pupil-teacher ratio by town.",
      # black
      "Proportion of blacks by town.",
      # lstat
      "Lower status of the population (percent).",
      # medv
      "Median value of homes ($1000s)."
    )

  # Build a table for data description
  dta_labs <-
    data.frame(cbind(
      Variable = names(cls),
      Description = lbls,
      type = cls
    ))

  # Build a named vector for labeling figures later/
  st_labs <- as.character(dta_labs$Description)
  names(st_labs) <- names(cls)

  ## Test plotting the rfsrc object
  expect_warning(
    gg_plt <- plot.gg_vimp(
      rfsrc_boston,
      lbls = st_labs,
      relative = TRUE,
      bars = rfsrc_boston$xvar.names
    ),
    "deprecated"
  )
  expect_s3_class(gg_plt, "ggplot")

  rf_boston <- randomForest::randomForest(medv ~ ., Boston)
  gg_dta <- gg_vimp(rf_boston)
  # Test varselect is the same
  expect_equal(gg_dta$vimp, as.vector(sort(rf_boston$importance, decreasing =
                                             TRUE)))

  gg_plt <- plot(gg_dta)
  expect_s3_class(gg_plt, "ggplot")

  rf_boston_noimp <- randomForest::randomForest(medv ~ ., Boston, importance = FALSE)
  rf_boston_noimp$importance <- NULL
  expect_warning(gg_dta <- gg_vimp(rf_boston_noimp))
  expect_s3_class(gg_dta, "gg_vimp")

})

test_that("gg_vimp.rfsrc single-outcome: positive flag correctly uses the VIMP column", {
  skip_on_cran()
  # Regression test for the bug where gg_dta$vimp was accessed but the column
  # is named "VIMP" (uppercase) in single-outcome rfsrc fits, leaving positive
  # always TRUE even for variables with non-positive VIMP.
  #
  # Force one VIMP non-positive so the test deterministically exercises the bug
  # condition. A zero-variance ("const") predictor is unreliable here:
  # permutation VIMP of a weak/constant variable can land slightly > 0 (and
  # rfsrc may drop a constant column), so it does not guarantee a non-positive
  # VIMP on every platform (observed failing on R-release). The pre-fix code
  # left `positive` TRUE regardless of the VIMP sign.
  data(airquality, package = "datasets")
  set.seed(2024L)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., data = na.omit(airquality),
                               ntree = 50, importance = TRUE)
  rf$importance[1] <- -1
  gg_dta <- gg_vimp(rf)

  expect_s3_class(gg_dta, "gg_vimp")
  expect_true("positive" %in% colnames(gg_dta))

  vimp_col <- intersect(c("vimp", "VIMP"), colnames(gg_dta))[1]
  expect_false(is.na(vimp_col))
  # The invariant, asserted for every row: positive is TRUE exactly when VIMP > 0.
  expect_equal(gg_dta$positive, gg_dta[[vimp_col]] > 0)
  # The injected -1 guarantees at least one non-positive VIMP, so the pre-fix
  # all-TRUE behavior would fail here.
  expect_true(any(!gg_dta$positive))
  expect_s3_class(plot(gg_dta), "ggplot")
})

test_that("gg_vimp.randomForest regression: vimp column present even when importance is IncNodePurity", {
  skip_on_cran()
  set.seed(20260817L)
  # Guard test: when randomForest stores importance as IncNodePurity (not X.IncMSE),
  # gg_vimp must still produce a 'vimp' column so plot.gg_vimp and the positive
  # flag work correctly.
  data(Boston, package = "MASS")
  # importance = FALSE (default) → $importance has only IncNodePurity
  rf_boston <- randomForest::randomForest(medv ~ ., data = Boston,
                                          importance = FALSE)
  gg_dta <- gg_vimp(rf_boston)

  expect_s3_class(gg_dta, "gg_vimp")
  expect_true("vimp" %in% colnames(gg_dta),
              info = "vimp column must exist regardless of original column name")
  expect_false(any(is.na(gg_dta$vimp)),
               info = "vimp values must not be NA")
  expect_true("positive" %in% colnames(gg_dta))
  expect_s3_class(plot(gg_dta), "ggplot")
})

## ── randomForest: one importance measure per ranking ─────────────────────────
## gg_vimp used to pivot every column of randomForest's $importance into a
## single `vimp` column and rank them together. %IncMSE (tens) and
## IncNodePurity (thousands) are incommensurable, so node purity swept the top
## of the ranking and the permutation values the user asked for by passing
## importance = TRUE were truncated off the end and never shown.

test_that("gg_vimp: randomForest importance=TRUE reports permutation VIMP", {
  skip_on_cran()
  skip_if_not_installed("randomForest")
  skip_if_not_installed("MASS")
  data(Boston, package = "MASS")
  set.seed(1)
  rf <- randomForest::randomForest(medv ~ ., Boston, importance = TRUE)
  skip_if_not(all(c("%IncMSE", "IncNodePurity") %in% colnames(rf$importance)),
              "randomForest did not store both measures")

  gg <- as.data.frame(gg_vimp(rf))

  # one measure only -- never both stacked in the same column
  expect_length(unique(gg$set), 1L)
  # and it is the permutation measure, not node purity
  expect_false(any(grepl("Purity", gg$set)))

  pct <- rf$importance[, "%IncMSE"]
  expect_equal(gg$vimp[1], unname(max(pct)))
  expect_equal(as.character(gg$vars[1]), names(which.max(pct)))
})

test_that("gg_vimp: randomForest importance=FALSE reports node purity, labelled", {
  skip_on_cran()
  skip_if_not_installed("randomForest")
  skip_if_not_installed("MASS")
  data(Boston, package = "MASS")
  set.seed(1)
  rf <- randomForest::randomForest(medv ~ ., Boston)
  expect_equal(colnames(rf$importance), "IncNodePurity")

  gg <- as.data.frame(gg_vimp(rf))
  expect_length(unique(gg$set), 1L)
  inc <- rf$importance[, "IncNodePurity"]
  expect_equal(gg$vimp[1], unname(max(inc)))
})

## The classification matrix mixes the same two scales: the per-class columns
## and MeanDecreaseAccuracy are permutation measures, MeanDecreaseGini is node
## impurity. Ranking them together left MeanDecreaseGini as the only survivor.
## The permutation columns are mutually commensurable, so they are kept and
## pivoted together, mirroring gg_vimp.rfsrc's all/<class> columns.

test_that("gg_vimp: randomForest classification importance=TRUE keeps the
          permutation block", {
  skip_on_cran()
  skip_if_not_installed("randomForest")
  set.seed(1)
  rf <- randomForest::randomForest(Species ~ ., iris, importance = TRUE)
  skip_if_not("MeanDecreaseGini" %in% colnames(rf$importance),
              "randomForest did not store node impurity")

  gg <- as.data.frame(gg_vimp(rf))

  # node impurity is incommensurable with the permutation columns, so it goes
  expect_false(any(grepl("Gini", gg$set)))
  # every permutation measure survives: one per class, plus the overall
  expect_setequal(
    unique(gg$set),
    c(levels(iris$Species), "MeanDecreaseAccuracy")
  )
  # and every variable is reported for every measure
  expect_equal(nrow(gg), 16L)

  # values are carried through untouched
  acc <- rf$importance[, "MeanDecreaseAccuracy"]
  got <- gg[gg$set == "MeanDecreaseAccuracy", ]
  expect_equal(
    got$vimp[order(as.character(got$vars))],
    unname(acc[order(names(acc))])
  )
})

test_that("gg_vimp: randomForest classification nvar counts variables, not rows", {
  skip_on_cran()
  skip_if_not_installed("randomForest")
  set.seed(1)
  rf <- randomForest::randomForest(Species ~ ., iris, importance = TRUE)

  gg <- as.data.frame(gg_vimp(rf, nvar = 2))

  # 2 variables x 4 permutation measures -- nvar truncates before the pivot,
  # so it never eats whole measures off the end of the ranking.
  expect_length(unique(as.character(gg$vars)), 2L)
  expect_equal(nrow(gg), 8L)

  # ... and it keeps the top nvar, not the first nvar. randomForest's
  # importance matrix arrives in model-matrix order, which is nothing to do
  # with rank, so trimming it unsorted would return the *least* important
  # variables while `@return` promises rank order.
  top2 <- names(sort(rf$importance[, "MeanDecreaseAccuracy"],
                     decreasing = TRUE))[1:2]
  expect_setequal(unique(as.character(gg$vars)), top2)
})

test_that("gg_vimp: rfsrc classification nvar keeps the top nvar, not the first", {
  set.seed(1)
  rf <- randomForestSRC::rfsrc(Species ~ ., iris, ntree = 100,
                               importance = TRUE)
  gg <- as.data.frame(gg_vimp(rf, nvar = 2))
  ## rfsrc's importance matrix is in predictor order, so trimming it unsorted
  ## returned the two least important variables. Rank by the overall "all"
  ## column, which is what which.outcome = 0 selects.
  top2 <- names(sort(rf$importance[, "all"], decreasing = TRUE))[1:2]
  expect_setequal(unique(as.character(gg$vars)), top2)
  expect_equal(nrow(gg), 2L * ncol(rf$importance))
})

test_that("gg_vimp: randomForest classification importance=FALSE falls back to
          node purity", {
  skip_on_cran()
  skip_if_not_installed("randomForest")
  set.seed(1)
  rf <- randomForest::randomForest(Species ~ ., iris)
  expect_equal(colnames(rf$importance), "MeanDecreaseGini")

  gg <- as.data.frame(gg_vimp(rf))
  expect_length(unique(gg$set), 1L)
  gini <- rf$importance[, "MeanDecreaseGini"]
  expect_equal(gg$vimp[1], unname(max(gini)))
})

make_mock_vimp <- function(vars = c("bpd", "vis", "age")) {
  d <- data.frame(vars = factor(vars, levels = vars),
                  vimp = c(0.3, 0.2, 0.1),
                  positive = TRUE,
                  stringsAsFactors = FALSE)
  class(d) <- c("gg_vimp", "data.frame")
  d
}

test_that("labels rename the variable axis", {
  p <- plot(make_mock_vimp(), labels = c(bpd = "BP Diastole"))
  built <- ggplot2::ggplot_build(p)
  expect_true("BP Diastole" %in% as.character(built$layout$panel_params[[1]]$y$get_labels()))
})

test_that("a partial label set is honoured -- regression for the length gate", {
  # Three variables, ONE label. The old code silently applied nothing.
  p <- plot(make_mock_vimp(), labels = c(bpd = "BP Diastole"))
  labs_out <- as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels())
  expect_true("BP Diastole" %in% labs_out)
  expect_true("vis" %in% labs_out)
})

test_that("lbls still works but warns about deprecation", {
  expect_warning(plot(make_mock_vimp(), lbls = c(bpd = "BP Diastole")),
                 "deprecated")
})

test_that("supplying both lbls and labels is an error", {
  expect_error(plot(make_mock_vimp(),
                    lbls = c(bpd = "A"), labels = c(bpd = "B")),
               "both")
})

test_that("gg_vimp: rfsrc without stored importance falls back to permutation VIMP", {
  skip_on_cran()
  set.seed(20261216L)
  rf <- randomForestSRC::rfsrc(mpg ~ ., data = mtcars, ntree = 50,
                               importance = "none")
  expect_null(rf$importance)

  set.seed(1L)
  expect_warning(gg_dta <- gg_vimp(rf), "does not contain VIMP")
  set.seed(1L)
  ref <- randomForestSRC::vimp(rf, importance = "permute")$importance

  expect_equal(setNames(gg_dta$vimp, as.character(gg_dta$vars)),
               ref[as.character(gg_dta$vars)])
})

test_that("gg_vimp: classification fallback keeps variable names and classes", {
  skip_on_cran()
  set.seed(20261216L)
  rf <- randomForestSRC::rfsrc(Species ~ ., data = iris, ntree = 50,
                               importance = "none")
  expect_null(rf$importance)

  set.seed(2L)
  expect_warning(gg_dta <- gg_vimp(rf), "does not contain VIMP")
  set.seed(2L)
  ref <- randomForestSRC::vimp(rf, importance = "permute")$importance

  expect_setequal(as.character(unique(gg_dta$vars)), rownames(ref))
  expect_setequal(unique(gg_dta$set), colnames(ref))
  for (cl in colnames(ref)) {
    rows <- gg_dta[gg_dta$set == cl, ]
    expect_equal(rows$vimp, unname(ref[as.character(rows$vars), cl]))
  }
  expect_identical(attr(gg_dta, "vimp_type"), "permute")
})

test_that("gg_vimp: survival fallback computes permutation VIMP", {
  skip_on_cran()
  set.seed(20261216L)
  data(veteran, package = "randomForestSRC")
  rf <- randomForestSRC::rfsrc(Surv(time, status) ~ ., data = veteran,
                               ntree = 50, importance = "none")
  expect_null(rf$importance)

  set.seed(3L)
  expect_warning(gg_dta <- gg_vimp(rf), "does not contain VIMP")
  set.seed(3L)
  ref <- randomForestSRC::vimp(rf, importance = "permute")$importance

  expect_equal(setNames(gg_dta$vimp, as.character(gg_dta$vars)),
               ref[as.character(gg_dta$vars)])
})

test_that("gg_vimp: vimp_type records the method an rfsrc fit stored", {
  skip_on_cran()
  set.seed(20261216L)
  rf_anti <- randomForestSRC::rfsrc(mpg ~ ., data = mtcars, ntree = 20,
                                    importance = TRUE)
  set.seed(20261216L)
  rf_perm <- randomForestSRC::rfsrc(mpg ~ ., data = mtcars, ntree = 20,
                                    importance = "permute")
  expect_match(attr(gg_vimp(rf_anti), "vimp_type"), "^anti")
  expect_match(attr(gg_vimp(rf_perm), "vimp_type"), "^permute")
})

test_that("gg_vimp: vimp_type is NULL when the method is not recorded", {
  skip_on_cran()
  set.seed(20261216L)
  rf_noforest <- randomForestSRC::rfsrc(mpg ~ ., data = mtcars, ntree = 20,
                                        importance = "permute",
                                        forest = FALSE)
  expect_null(attr(gg_vimp(rf_noforest), "vimp_type"))
  set.seed(20261216L)
  rf <- randomForest::randomForest(mpg ~ ., data = mtcars, ntree = 20,
                                   importance = TRUE)
  expect_null(attr(gg_vimp(rf), "vimp_type"))
})

test_that("gg_vimp adds jackknife intervals for a subsample() result", {
  skip_on_cran()
  set.seed(7)
  airq <- na.omit(airquality)
  rf <- randomForestSRC::rfsrc(Ozone ~ ., airq, ntree = 30, importance = TRUE)
  smp <- randomForestSRC::subsample(rf, B = 5, verbose = FALSE)
  gg_dta <- gg_vimp(smp)

  expect_s3_class(gg_dta, "gg_vimp")
  expect_true(all(c("se", "lower", "upper") %in% colnames(gg_dta)))
  # The bars are the full forest's VIMP, unchanged.
  expect_equal(gg_dta$vimp, unname(sort(rf$importance, decreasing = TRUE)))
  # The interval is randomForestSRC's own.
  ref <- randomForestSRC::extract.subsample(smp,
                                            standardize = FALSE)$var.jk.sel.Z
  ref <- ref[as.character(gg_dta$vars), ]
  expect_equal(gg_dta$lower, ref$lower, ignore_attr = TRUE)
  expect_equal(gg_dta$upper, ref$upper, ignore_attr = TRUE)
  expect_equal(nrow(gg_vimp(smp, nvar = 2)), 2L)

  gg_plt <- plot(gg_dta)
  geoms <- vapply(gg_plt$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomErrorbar" %in% geoms)
  # Relative VIMP scales the interval with the bar.
  rel <- ggplot2::layer_data(plot(gg_dta, relative = TRUE), 2)
  expect_equal(max(rel$ymax), max(gg_dta$upper) / max(gg_dta$vimp))

  expect_equal(attr(gg_dta, "vimp_type"), "anti")

  # subsample() computes importance for a forest grown without it, but does
  # not record the method; gg_vimp() then names none.
  rf0 <- randomForestSRC::rfsrc(Ozone ~ ., airq, ntree = 10)
  smp0 <- randomForestSRC::subsample(rf0, B = 2, verbose = FALSE)
  gg0 <- gg_vimp(smp0)
  expect_false(anyNA(gg0$se))
  expect_null(attr(gg0, "vimp_type"))
})

test_that("gg_vimp subsample intervals cover only the overall class set", {
  skip_on_cran()
  set.seed(7)
  rf <- randomForestSRC::rfsrc(Species ~ ., iris, ntree = 30,
                               importance = TRUE)
  smp <- randomForestSRC::subsample(rf, B = 3, verbose = FALSE)
  gg_dta <- gg_vimp(smp)
  expect_false(anyNA(gg_dta$se[gg_dta$set == "all"]))
  expect_true(all(is.na(gg_dta$se[gg_dta$set != "all"])))
  expect_s3_class(plot(gg_dta), "ggplot")
})

test_that("plot.gg_vimp colors positive VIMP blue and the rest red", {
  gg_dta <- structure(
    data.frame(vars = factor(c("a", "b", "c"), levels = c("c", "b", "a")),
               set = "VIMP", vimp = c(2, 1, -0.5),
               positive = c(TRUE, TRUE, FALSE)),
    class = c("gg_vimp", "data.frame"))
  fills <- ggplot2::layer_data(plot(gg_dta))$fill
  expect_equal(fills, ifelse(gg_dta$positive, "steelblue", "firebrick"))
  # One sign only: no legend.
  gg_pos <- gg_dta[1:2, ]
  built <- ggplot2::ggplot_build(plot(gg_pos))
  expect_identical(built$plot$scales$get_scales("fill")$guide, "none")
})
