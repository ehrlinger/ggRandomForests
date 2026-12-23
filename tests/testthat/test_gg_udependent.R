# Tests for gg_udependent (Phase 3)

## ── Helpers ──────────────────────────────────────────────────────────────────

make_uvp <- function(ntree = 25L) {
  # uvarpro() defaults to method = "auto", which grows a multivariate forest
  # from a real formula, so yvar.wt is non-empty and it does NOT trip the
  # entry.c:184 gcc-UBSAN report. Runs on CRAN. See helper-varpro-fixtures.R
  # for the calls that DO reach rfsrc without a formula.
  set.seed(42L)
  varPro::uvarpro(iris[, -5L], ntree = ntree)
}

# gg_udependent() recomputes varPro::get.beta.entropy() on every call (~1.5s,
# the only slow step, and a pure function of the fit). The tests below exercise
# the same fit under several argument combinations, so memoise the result per
# argument signature: identical coverage, but one entropy computation per
# distinct call instead of one per test (this file was ~24s of the suite).
.ggu_cache <- new.env(parent = emptyenv())

# .quiet = TRUE suppresses warnings only for callers that legitimately warn
# (the empty-graph threshold cases); every other call leaves warnings live so
# an unexpected new warning still surfaces as a test failure.
make_ggu <- function(..., .quiet = FALSE) {
  key <- paste(deparse(list(...)), collapse = "")
  if (is.null(.ggu_cache[[key]])) {
    .ggu_cache[[key]] <- if (.quiet) {
      suppressWarnings(gg_udependent(make_uvp(), ...))
    } else {
      gg_udependent(make_uvp(), ...)
    }
  }
  .ggu_cache[[key]]
}

## ── Input validation ─────────────────────────────────────────────────────────

test_that("gg_udependent: missing object -> stop", {
  expect_error(gg_udependent(), regexp = "object")
})

test_that("gg_udependent: non-uvarpro object -> stop", {
  expect_error(gg_udependent(list(x = 1)), regexp = "uvarpro")
})

test_that("gg_udependent: non-positive threshold -> stop", {
  skip_on_cran()
  uv <- make_uvp()
  expect_error(gg_udependent(uv, threshold = -0.1), regexp = "threshold")
  expect_error(gg_udependent(uv, threshold = 0),    regexp = "threshold")
})

## ── Class & structure ────────────────────────────────────────────────────────

test_that("gg_udependent returns gg_udependent class", {
  skip_on_cran()
  expect_s3_class(make_ggu(), "gg_udependent")
})

test_that("gg_udependent$edges has required columns", {
  skip_on_cran()
  gg <- make_ggu()
  expect_true(all(c("variable_from", "variable_to", "weight") %in% names(gg$edges)))
  expect_type(gg$edges$weight, "double")
})

test_that("gg_udependent$nodes has required columns", {
  skip_on_cran()
  gg <- make_ggu()
  expect_true(all(c("variable", "degree", "selected") %in% names(gg$nodes)))
  expect_s3_class(gg$nodes$variable, "factor")
  expect_type(gg$nodes$degree,   "integer")
  expect_type(gg$nodes$selected, "logical")
})

test_that("gg_udependent$graph is an igraph", {
  skip_on_cran()
  skip_if_not_installed("igraph")
  gg <- make_ggu()
  expect_true(igraph::is_igraph(gg$graph))
})

test_that("gg_udependent directed=TRUE returns directed igraph", {
  skip_on_cran()
  skip_if_not_installed("igraph")
  gg <- make_ggu(directed = TRUE)
  expect_true(igraph::is_directed(gg$graph))
})

test_that("gg_udependent directed=FALSE returns undirected igraph", {
  skip_on_cran()
  skip_if_not_installed("igraph")
  gg <- make_ggu(directed = FALSE)
  expect_false(igraph::is_directed(gg$graph))
})

test_that("gg_udependent$edges is empty data frame (not NULL) for empty graph", {
  skip_on_cran()
  # threshold=999 -> no edges -> empty graph
  gg <- make_ggu(threshold = 999, .quiet = TRUE)
  expect_false(is.null(gg$edges))
  expect_s3_class(gg$edges, "data.frame")
  expect_equal(nrow(gg$edges), 0L)
})

test_that("gg_udependent$nodes is empty data frame for empty graph", {
  skip_on_cran()
  gg <- make_ggu(threshold = 999, .quiet = TRUE)
  expect_false(is.null(gg$nodes))
  expect_equal(nrow(gg$nodes), 0L)
})

## ── Provenance ───────────────────────────────────────────────────────────────

test_that("gg_udependent provenance has all expected fields", {
  skip_on_cran()
  gg   <- make_ggu()
  prov <- attr(gg, "provenance")
  expect_type(prov, "list")
  expect_true(all(c("threshold", "q.signal", "directed", "min.degree",
                    "pre.filter", "beta.mat.supplied",
                    "xvar.names", "n") %in% names(prov)))
})

test_that("gg_udependent provenance threshold matches argument", {
  skip_on_cran()
  gg <- make_ggu(threshold = 0.5)
  expect_equal(attr(gg, "provenance")$threshold, 0.5)
})

## ── S3 companions ────────────────────────────────────────────────────────────

test_that("print.gg_udependent returns object invisibly", {
  skip_on_cran()
  gg  <- make_ggu()
  out <- capture.output(ret <- print(gg))
  expect_identical(ret, gg)
  expect_true(any(grepl("gg_udependent", out)))
})

test_that("summary.gg_udependent returns summary.gg_udependent class", {
  skip_on_cran()
  gg <- make_ggu()
  s  <- summary(gg)
  expect_s3_class(s, "summary.gg_udependent")
})

test_that("autoplot.gg_udependent returns a ggplot", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg <- make_ggu()
  expect_s3_class(ggplot2::autoplot(gg), "ggplot")
})

## ── Plot smoke tests ─────────────────────────────────────────────────────────

test_that("plot.gg_udependent default returns a ggplot", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg <- make_ggu()
  p  <- plot(gg)
  expect_s3_class(p, "ggplot")
})

test_that("plot.gg_udependent draws arrowheads only on a directed graph", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  edge_arrow <- function(p) {
    is_edge <- vapply(p$layers, function(l) inherits(l$geom, "GeomEdgePath"),
                      logical(1))
    p$layers[[which(is_edge)]]$geom_params$arrow
  }
  expect_s3_class(edge_arrow(plot(make_ggu(directed = TRUE))), "arrow")
  expect_null(edge_arrow(plot(make_ggu(directed = FALSE))))
})

test_that("directed edges from above stop clear of the node's label", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  cap <- unclass(.udep_end_cap(above = c(TRUE, TRUE, FALSE),
                               label = c("Sepal.Length", "rm", "rm")))
  expect_identical(cap$geometry, c("rect", "rect", "circle"))
  expect_gt(cap$width[1L], cap$width[2L])      # follows the label's width
  expect_gt(cap$height[2L], cap$height[3L])

  # A label with a line break is taller, and the box has to cover all of it.
  tall <- "Sepal\nLength"
  cap2 <- unclass(.udep_end_cap(above = TRUE, label = tall))
  expect_gt(cap2$height / 2,
            .udep_label_gap + .udep_label_cm(tall)$height)
  expect_gt(cap2$height, cap$height[1L])
})

test_that("plot.gg_udependent builds without opening a graphics device", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg  <- make_ggu()
  dir <- tempfile("udep-device")
  dir.create(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  grDevices::graphics.off()

  p <- plot(gg)
  expect_null(grDevices::dev.list())
  # Building must not leave the default device's Rplots.pdf behind either.
  ggplot2::ggplot_build(p)
  expect_null(grDevices::dev.list())
  expect_length(list.files(dir), 0L)

  # An open device stays open and current.
  grDevices::pdf(NULL)
  dev <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(dev), add = TRUE)
  plot(gg)
  expect_identical(grDevices::dev.cur(), dev)
  expect_length(grDevices::dev.list(), 1L)
})

test_that("printing plot.gg_udependent to an open device writes one page", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg  <- make_ggu()
  dir <- tempfile("udep-pages")
  dir.create(dir)
  # onefile = FALSE writes one file per page, so a blank first page shows up.
  grDevices::pdf(file.path(dir, "p%d.pdf"), onefile = FALSE)
  dev <- grDevices::dev.cur()
  print(plot(gg))
  grDevices::dev.off(dev)
  expect_length(list.files(dir), 1L)
})

test_that("plot.gg_udependent leaves room for a long node label", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg   <- make_ggu()
  long <- stats::setNames(strrep("W", 30L), igraph::V(gg$graph)$name[1L])
  room <- function(p) as.numeric(p$theme$legend.box.spacing)
  expect_gt(room(plot(gg, labels = long)), room(plot(gg)))
})

test_that("plot.gg_udependent labels have an opaque fill", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  d <- ggplot2::ggplot_build(plot(make_ggu()))$data
  lab <- Filter(function(x) all(c("label", "fill") %in% names(x)), d)
  expect_length(lab, 1L)
  expect_true(all(lab[[1L]]$fill == "white"))
})

test_that("plot.gg_udependent layout='kk' returns a ggplot", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg <- make_ggu()
  p  <- plot(gg, layout = "kk")
  expect_s3_class(p, "ggplot")
})

test_that("plot.gg_udependent empty graph -> stop with informative message", {
  skip_on_cran()
  gg <- make_ggu(threshold = 999, .quiet = TRUE)
  expect_error(plot(gg), regexp = "no edges")
})

## ── vdiffr snapshots — see test_snapshots.R ──────────────────────────────────
## Visual regression tests for plot.gg_udependent are in test_snapshots.R
## (guarded by VDIFFR_RUN_TESTS=true), following the package convention.

## ---- labels= on the node text (issue #243) ---------------------------------

# The node text is drawn by geom_node_label(); ggraph resolves node data at
# build time, so read the built layer rather than the graph.
.ggu_node_labels <- function(p) {
  built <- ggplot2::ggplot_build(p)
  lab <- unlist(lapply(built$data, function(d) {
    if ("label" %in% names(d)) as.character(d$label) else NULL
  }))
  sort(unique(lab))
}

test_that("plot.gg_udependent labels the node text", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg <- make_ggu()
  raw <- igraph::V(gg$graph)$name
  target <- raw[1L]

  p <- plot(gg, labels = stats::setNames("RENAMED NODE", target))
  labs <- .ggu_node_labels(p)

  expect_true("RENAMED NODE" %in% labs)
  expect_false(target %in% labs)
  if (length(raw) > 1L) expect_true(raw[2L] %in% labs)   # fallback per node
})

test_that("plot.gg_udependent leaves the igraph vertex key untouched", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg <- make_ggu()
  raw <- igraph::V(gg$graph)$name
  target <- raw[1L]

  # 'name' is the vertex key the edge-weight backfill matches on, so relabelling
  # must not rewrite it, and the display string must live on a separate
  # attribute.
  expect_null(igraph::vertex_attr(gg$graph, "node_label"))

  p <- plot(gg, labels = stats::setNames("RENAMED NODE", target))

  # The caller's graph is untouched: same key, and still no display attribute.
  expect_equal(igraph::V(gg$graph)$name, raw)
  expect_null(igraph::vertex_attr(gg$graph, "node_label"))

  # ...while the drawn node text did change, so the two are genuinely distinct.
  expect_true("RENAMED NODE" %in% .ggu_node_labels(p))
})

test_that("plot.gg_udependent with labels = NULL keeps the raw node names", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg <- make_ggu()
  raw <- igraph::V(gg$graph)$name

  expect_true(all(raw %in% .ggu_node_labels(plot(gg))))
})

test_that("plot.gg_udependent warns once when no label resolves", {
  skip_on_cran()
  skip_if_not_installed("ggraph")
  gg <- make_ggu()
  target <- igraph::V(gg$graph)$name[1L]

  expect_warning(plot(gg, labels = stats::setNames("", target)),
                 "No variable labels")
})

## ── Mixed-type data: non-square get.beta.entropy() (#320) ──────────────────────

# mtcars with three factors. get.beta.entropy() on this fit is non-square:
# rows are the variables that produced releases, columns every one-hot
# predictor column. Memoised so the entropy is computed once per file.
.ggu_mixed <- new.env(parent = emptyenv())
make_mixed_uvp <- function() {
  if (is.null(.ggu_mixed$fit)) {
    mt <- mtcars
    mt$cyl  <- factor(mt$cyl)
    mt$gear <- factor(mt$gear)
    mt$am   <- factor(mt$am)
    set.seed(1L)
    .ggu_mixed$fit  <- varPro::uvarpro(mt, ntree = 50L)
    .ggu_mixed$beta <- varPro::get.beta.entropy(.ggu_mixed$fit)
  }
  .ggu_mixed
}

test_that("gg_udependent handles a non-square dependency matrix", {
  skip_on_cran()
  set.seed(1L)
  mx <- make_mixed_uvp()
  # Precondition: the fixture really is non-square, or this test proves nothing.
  expect_false(nrow(mx$beta) == ncol(mx$beta))

  gg <- gg_udependent(mx$fit, threshold = 0.1, beta.mat = mx$beta)
  expect_s3_class(gg, "gg_udependent")
  expect_s3_class(gg$graph, "igraph")
})

test_that("gg_udependent drops edges between levels of the same factor", {
  skip_on_cran()
  set.seed(1L)
  mx <- make_mixed_uvp()
  # threshold so low that every non-zero entry would otherwise be an edge
  gg <- gg_udependent(mx$fit, threshold = 1e-8, beta.mat = mx$beta)
  vmap <- attr(mx$fit$x, "xvar.map")
  same <- vmap[gg$edges$variable_from] == vmap[gg$edges$variable_to]
  expect_false(any(same))
})

test_that("gg_udependent pre.filter and beta.mat are named-only", {
  # After `...`, so a positional extra still reaches sdependent() as before.
  f <- names(formals(gg_udependent))
  dots <- which(f == "...")
  expect_true(all(match(c("pre.filter", "beta.mat"), f) > dots))
})

test_that("gg_udependent beta.mat must be a named numeric matrix", {
  mx <- make_mixed_uvp()
  expect_error(gg_udependent(mx$fit, beta.mat = 1:4), "beta.mat")
  expect_error(gg_udependent(mx$fit, beta.mat = unname(mx$beta)), "beta.mat")
})

test_that("gg_udependent forwards pre.filter to get.beta.entropy", {
  skip_on_cran()
  mx <- make_mixed_uvp()
  set.seed(1L)
  unfiltered <- varPro::get.beta.entropy(mx$fit, pre.filter = FALSE)
  # Precondition: pre.filter changes the matrix, or equality proves nothing.
  expect_false(identical(dim(unfiltered), dim(mx$beta)))

  set.seed(1L)
  gg <- gg_udependent(mx$fit, threshold = 0.1, pre.filter = FALSE)
  from_mat <- gg_udependent(mx$fit, threshold = 0.1, beta.mat = unfiltered)
  expect_equal(gg$edges, from_mat$edges)

  # Provenance tells the two routes apart, so a graph can be audited later.
  prov <- attr(gg, "provenance")
  expect_identical(prov$pre.filter, FALSE)
  expect_false(prov$beta.mat.supplied)
  prov_mat <- attr(from_mat, "provenance")
  expect_identical(prov_mat$pre.filter, NA)
  expect_true(prov_mat$beta.mat.supplied)
})
