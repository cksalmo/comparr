#' Symmetric left/right layout for a lateralised graph
#'
#' Lays out a graph whose nodes are named `<cell_type>_L`/`<cell_type>_R`
#' (see [lateralize_type_edges()]) as two mirror-image halves: left nodes at
#' negative x, their right twins at the same distance on the positive side,
#' and midline nodes (no side suffix) on the axis at x = 0.
#'
#' Nodes are placed in horizontal layers by `layer_attr` (by default
#' `super_class`), top to bottom in `layer_order`; values not in
#' `layer_order` (e.g. `"Other"`) share one layer at the bottom, and empty
#' layers are skipped. Within each layer, the order comes from a Sugiyama
#' layout of the graph with each left/right pair merged into one node, which
#' keeps connected types near each other and reduces edge crossings. It's a
#' starting point, meant to be refined by hand in Cytoscape with
#' [mirror_cytoscape_layout()].
#'
#' Coordinates follow Cytoscape's convention: y increases downwards, so the
#' first layer is at the top.
#'
#' Run this on the graph with the most nodes, e.g. the [subtract_graphs()]
#' result, which has every node from both sexes, then apply the same table to
#' each graph with [apply_layout_table()] so they all line up.
#'
#' @param g An igraph object with lateralised node names.
#' @param layer_attr Vertex attribute used for the layers. Default `"super_class"`.
#'   If the graph doesn't have it, all nodes go in one layer, with a warning.
#' @param layer_order Layer values from top to bottom.
#' @param sep Separator before the side letter. Default `"_"`.
#' @param x_spacing Horizontal distance between neighbouring nodes in a half.
#' @param y_spacing Vertical distance between layers.
#' @param midline_gap Distance from the axis to the innermost left/right nodes.
#'
#' @return A data frame with columns `name`, `x`, `y`, one row per node.
#'
#' @examples
#' g <- igraph::graph_from_data_frame(data.frame(
#'   from = c("DNa_L", "DNa_R", "DNa_L", "VUM"),
#'   to   = c("MNb_L", "MNb_R", "MNb_R", "MNb_L")))
#' igraph::V(g)$super_class <- c("DN", "DN", "IN", "MN", "MN")
#' layout_symmetric(g)
#'
#' @export
layout_symmetric <- function(g, layer_attr = "super_class",
                             layer_order = c("DN", "AN", "IN", "MN", "EN", "VC",
                                             "AVC", "SN", "SA", "EA"),
                             sep = "_", x_spacing = 100, y_spacing = 250,
                             midline_gap = 100) {

  if (!igraph::is_igraph(g)) stop("`g` must be an igraph object.", call. = FALSE)

  names <- igraph::V(g)$name
  if (is.null(names)) stop("`g` needs vertex names.", call. = FALSE)
  side <- .node_side(names, sep)
  base <- .base_name(names, sep)

  layer_value <- igraph::vertex_attr(g, layer_attr)
  if (is.null(layer_value)) {
    warning("`g` has no '", layer_attr, "' vertex attribute; putting all nodes in one layer.",
            call. = FALSE)
    layer_value <- rep(NA_character_, length(names))
  }

  # One entry per base cell type (a left/right pair, or a midline node)
  bases <- unique(base)
  base_layer_value <- vapply(bases, function(b) {
    v <- layer_value[base == b]
    v <- v[!is.na(v)]
    if (length(v) == 0) NA_character_ else as.character(v[1])
  }, character(1))
  layer_idx <- match(base_layer_value, layer_order)
  layer_idx[is.na(layer_idx)] <- length(layer_order) + 1
  layer_rank <- match(layer_idx, sort(unique(layer_idx)))   # skip empty layers
  base_is_midline <- vapply(bases, function(b) all(side[base == b] == "M"), logical(1))

  # Order within layers from a Sugiyama layout of the pair-merged graph
  el <- igraph::as_edgelist(g, names = TRUE)
  merged <- igraph::graph_from_data_frame(
    data.frame(from = .base_name(el[, 1], sep), to = .base_name(el[, 2], sep)),
    directed = TRUE, vertices = data.frame(name = bases))
  merged <- igraph::simplify(merged)
  sugiyama_x <- igraph::layout_with_sugiyama(
    merged, layers = layer_rank[match(igraph::V(merged)$name, bases)])$layout[, 1]
  sugiyama_x <- sugiyama_x[match(bases, igraph::V(merged)$name)]

  base_x <- stats::setNames(numeric(length(bases)), bases)   # left-half x (<= 0)
  base_y <- stats::setNames(numeric(length(bases)), bases)

  for (r in unique(layer_rank)) {
    layer_y <- (r - 1) * y_spacing

    # Bilateral pairs: keep the Sugiyama left-to-right order in the left half,
    # ending next to the axis; the right half is its mirror image
    lateral <- bases[layer_rank == r & !base_is_midline]
    if (length(lateral) > 0) {
      ordered <- lateral[order(sugiyama_x[match(lateral, bases)], lateral)]
      k <- length(ordered)
      base_x[ordered] <- -(midline_gap + (k - seq_len(k)) * x_spacing)
      base_y[ordered] <- layer_y
    }

    # Midline nodes: on the axis, spread vertically if a layer has several
    mid <- bases[layer_rank == r & base_is_midline]
    if (length(mid) > 0) {
      ordered <- mid[order(sugiyama_x[match(mid, bases)], mid)]
      n <- length(ordered)
      offsets <- if (n == 1) 0 else seq(-0.3, 0.3, length.out = n) * y_spacing
      base_x[ordered] <- 0
      base_y[ordered] <- layer_y + offsets
    }
  }

  x <- unname(base_x[base])
  x[side == "R"] <- -x[side == "R"]

  data.frame(name = names, x = x, y = unname(base_y[base]), stringsAsFactors = FALSE)
}
