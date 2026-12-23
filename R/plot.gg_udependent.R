##=============================================================================
#' Plot a \code{gg_udependent} variable dependency graph
#'
#' Draws the dependency graph held in a \code{gg_udependent} object as a
#' ggraph network.  Node color marks whether a variable made the signal
#' set, and the width and opacity of an edge tell you how strong the
#' dependency between its two variables is.
#'
#' @section Reading the network:
#' Each node is a variable; each edge is a cross-variable dependency
#' that cleared the threshold passed to \code{gg_udependent}. The
#' Fruchterman-Reingold layout (the default) places mutually connected
#' variables near each other, so the picture tends to show hubs and
#' the clusters around them rather than a tidy ring. The eye usually
#' goes first to the largest blue node: a variable that is both in
#' the signal set and connects to many others is a hub of the
#' dependency structure. Edges with wider, more opaque strokes are
#' stronger dependencies; thin, faint edges sit near the threshold and
#' are the ones that would disappear first if you raised it.
#'
#' In a directed graph each edge ends in an arrowhead. The edge from
#' \eqn{i} to \eqn{j} carries \eqn{I[i, j]}: how much knowing \eqn{j}
#' helps separate \eqn{i}'s regions from their release. The arrow does not
#' mean that \eqn{i} causes \eqn{j}. An edge with a head at both ends is
#' two dependencies, one each way. With \code{directed = FALSE} there are
#' no arrowheads.
#'
#' Gray, low-degree nodes are the ones UVarPro thinks are not
#' contributing much to the structure. (Truly isolated nodes are
#' dropped by `gg_udependent()` before the graph is drawn; what you
#' see is the connected component.) A cluster of mutually
#' connected variables is worth checking for redundancy; they may be
#' several views of the same underlying quantity.
#'
#' @section What this tells you:
#' Use the figure to pick a working set of variables: the hubs and
#' their immediate neighbors are the candidates UVarPro flags as
#' carrying structure. If a cluster of high-degree variables looks
#' like it might be measuring the same thing, that is a cue to look at
#' their pairwise correlations or fit them as a block rather than
#' individually. The threshold and layout are recorded in the caption
#' so a different choice is easy to spot in a later figure.
#'
#' @param x A \code{gg_udependent} object from \code{\link{gg_udependent}}.
#' @param layout Character; the igraph/ggraph layout algorithm.  Common
#'   choices are \code{"fr"} (Fruchterman-Reingold, the default),
#'   \code{"kk"} (Kamada-Kawai), \code{"stress"}, \code{"circle"}, and
#'   \code{"grid"}.
#' @param labels Optional variable labels for the node text. One of: a named
#'   character vector (\code{c(bpd = "BP Diastole")}); a labelled data frame,
#'   whose \code{attr(col, "label")} values are read; or a two-column
#'   \code{key}/\code{label} data frame. Nodes with no label keep their raw
#'   name. Defaults to \code{NULL} (raw names).
#' @param ... Not currently used.
#'
#' @details
#' This plot needs the \pkg{ggraph} package, which is in \code{Suggests}
#' rather than installed for you.  If it is missing, run
#' \code{install.packages("ggraph")}.
#'
#' A signal variable (\code{selected = TRUE}) gets a blue node
#' (\code{#4e8fcd}); the rest are gray (\code{#888888}).  Node size grows
#' with degree.  Edge width and opacity both grow with the raw dependency
#' weight \code{I[i,j]}.  Each label sits just above its node, on a white
#' background, so the node's color and size stay visible.
#'
#' @return A \code{ggplot} object (built via ggraph).
#'
#' @seealso \code{\link{gg_udependent}}
#'
#' @examples
#' \donttest{
#' if (requireNamespace("ggraph", quietly = TRUE)) {
#'   set.seed(42)
#'   uv <- varPro::uvarpro(iris[, -5], ntree = 50)
#'   plot(gg_udependent(uv))
#' }
#' }
#'
#' @name plot.gg_udependent
#' @importFrom ggplot2 aes labs scale_color_manual theme_void
#' @importFrom igraph vertex_attr V edge_attr as_data_frame E
#' @export
plot.gg_udependent <- function(x, layout = "fr", labels = NULL, ...) {
  prov <- attr(x, "provenance")

  if (is.null(x$graph) || nrow(x$edges) == 0L) {
    stop("gg_udependent: no edges to plot. ",
         "Lower threshold (currently ", prov$threshold,
         ") to detect dependencies.",
         call. = FALSE)
  }

  if (!requireNamespace("ggraph", quietly = TRUE)) {
    stop("Install the 'ggraph' package to use plot.gg_udependent(): ",
         "install.packages('ggraph')", call. = FALSE)
  }

  ## Ensure vertex attributes are present (guard against old objects) --------
  if (is.null(igraph::vertex_attr(x$graph, "selected"))) {
    sel <- x$nodes$selected[match(igraph::V(x$graph)$name,
                                   as.character(x$nodes$variable))]
    igraph::V(x$graph)$selected <- sel
  }
  if (is.null(igraph::vertex_attr(x$graph, "degree"))) {
    deg <- x$nodes$degree[match(igraph::V(x$graph)$name,
                                 as.character(x$nodes$variable))]
    igraph::V(x$graph)$degree <- deg
  }

  ## Edge-weight backfill: guard for legacy objects saved before edge weights
  ## were stored on the igraph.  Order-insensitive for undirected graphs.
  if (is.null(igraph::edge_attr(x$graph, "weight"))) {
    prov_d    <- isTRUE(attr(x, "provenance")$directed)
    edge_list <- igraph::as_data_frame(x$graph, what = "edges")
    if (prov_d) {
      idx <- match(paste(edge_list$from, edge_list$to),
                   paste(x$edges$variable_from, x$edges$variable_to))
    } else {
      key_g <- paste(pmin(edge_list$from, edge_list$to),
                     pmax(edge_list$from, edge_list$to))
      key_e <- paste(pmin(x$edges$variable_from, x$edges$variable_to),
                     pmax(x$edges$variable_from, x$edges$variable_to))
      idx <- match(key_g, key_e)
    }
    igraph::E(x$graph)$weight <- x$edges$weight[idx]
  }

  ## Node text is a display concern.  'name' is the igraph vertex key that the
  ## edge-weight backfill above matches on, so write the display string to a
  ## separate attribute and leave the key alone.  Set unconditionally so the
  ## aes() below is the same in both branches.
  lab_lookup <- .forest_labels(labels)
  igraph::V(x$graph)$node_label <-
    .apply_forest_labels(igraph::V(x$graph)$name, lab_lookup)

  ## Half the widest label, in cm: the most a label can overhang its node.
  node_label <- igraph::V(x$graph)$node_label
  label_cm   <- .udep_label_cm(node_label)
  overhang   <- max(label_cm$width) / 2
  ## vjust counts label heights; this puts every label the same distance above
  ## its node, however many lines it has.
  igraph::V(x$graph)$label_vjust <- -.udep_label_gap / label_cm$height
  ## A label with line breaks stands taller, so it needs more room at the top.
  n_lines    <- max(lengths(strsplit(node_label, "\n", fixed = TRUE)), 1L)

  edge_aes <- ggplot2::aes(width = .data[["weight"]],
                           alpha = .data[["weight"]])
  edges <- if (igraph::is_directed(x$graph)) {
    cap <- ggplot2::aes(end_cap = .udep_end_cap(
      above = .data[["y"]] > .data[["yend"]],
      label = .data[["node2.node_label"]]))
    ggraph::geom_edge_link(
      utils::modifyList(edge_aes, cap),
      color = "#4e8fcd",
      arrow = ggplot2::arrow(length = ggplot2::unit(2.5, "mm"),
                             type = "closed")
    )
  } else {
    ggraph::geom_edge_link(edge_aes, color = "#4e8fcd")
  }

  ggraph::ggraph(x$graph, layout = layout) +
    edges +
    ggraph::geom_node_point(
      ggplot2::aes(color = factor(.data[["selected"]]),
                   size  = .data[["degree"]])
    ) +
    ggraph::geom_node_label(
      ggplot2::aes(label = .data[["node_label"]],
                   vjust = .data[["label_vjust"]]),
      ## theme_void()'s paper is transparent from ggplot2 4.0, and geom_label
      ## takes its default fill from it, so set the fill here.
      fill = "white", size = 3, show.legend = FALSE
    ) +
    ## Room for the labels: above the top node, and beyond the outermost nodes
    ## on either side (the legend is on the right).
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0.05, 0.15 + 0.12 * (n_lines - 1)))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::scale_color_manual(
      values = c("TRUE" = "#4e8fcd", "FALSE" = "#888888"),
      guide  = "none"
    ) +
    ggraph::scale_edge_width(range = c(0.5, 2.5), guide = "none") +
    ggraph::scale_edge_alpha(range = c(0.3, 1.0),  guide = "none") +
    ggplot2::labs(
      size    = "Degree",
      caption = paste0("Dependency threshold: ", prov$threshold,
                       ". Layout: ", layout, ".")
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.margin        = ggplot2::margin(l = overhang, r = 0.1, unit = "cm"),
      legend.box.spacing = ggplot2::unit(overhang, "cm")
    )
}

## Distance in cm from a node's center to the bottom of its label.
.udep_label_gap <- 0.29

## Width and height in cm of node labels, at the size geom_node_label() draws
## them.
#' @noRd
.udep_label_cm <- function(label) {
  ## Measuring text needs a graphics device.  Always use a null one: with none
  ## open, R would open its default and leave Rplots.pdf behind, and measuring
  ## on the caller's would start a page there before the plot is drawn.
  old <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    if (old > 1L) grDevices::dev.set(old)
  })
  unclass(ggraph::label_rect(label, fontsize = 3 * ggplot2::.pt))[
    c("width", "height")]
}

## Where a directed edge stops, so that its arrowhead is not hidden.  The label
## sits above its node, so an edge arriving from above stops at a box around
## node and label; one from below stops at a circle around the node.
#' @noRd
.udep_end_cap <- function(above, label) {
  size <- .udep_label_cm(label)
  ## The box is centered on the node, so it is twice the distance from there to
  ## the label's top edge, plus a small margin.
  ggraph::geometry(
    type   = ifelse(above, "rect", "circle"),
    width  = ifelse(above, size$width + 0.3, 0.7),
    height = ifelse(above, 2 * (.udep_label_gap + size$height) + 0.17, 0.7)
  )
}
