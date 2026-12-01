#' Drop below-threshold edges before plotting
#'
#' Internal helper for `plot_directional_analysis()`. Drops edges below
#' `threshold_pct` (percent of `edge_width_scale_factor`-scaled weight). A
#' shared node's edge is kept if *either* hub's edge to it passes threshold,
#' even if the other doesn't.
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`
#'   and a `weight` edge attribute.
#' @param coi Cell type of interest (hub prefix).
#' @param threshold_pct Minimum percent an edge must meet to be kept.
#' @param graph_type `"outward"`, `"inward"`, or `"both"` - determines which
#'   direction is used to compute shared nodes.
#' @param edge_width_scale_factor Divisor used to convert edge weights back to percentages.
#'
#' @return An igraph subgraph.
#' @noRd
filter_edges_for_plot <- function(g, coi,
                                   threshold_pct,
                                   graph_type = "both",
                                   edge_width_scale_factor) {
  if (igraph::ecount(g) == 0) return(g)

  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")

  edge_list <- igraph::as_edgelist(g)
  edges_to_keep <- c()

  if (graph_type == "outward") {
    shared_nodes <- get_shared_nodes(g, coi, direction = "output")
  } else if (graph_type == "inward") {
    shared_nodes <- get_shared_nodes(g, coi, direction = "input")
  } else {
    shared_nodes <- get_shared_nodes(g, coi, direction = "both")
  }

  for (i in 1:igraph::ecount(g)) {
    from_node <- edge_list[i, 1]
    to_node <- edge_list[i, 2]
    weight_pct <- igraph::E(g)$weight[i] / edge_width_scale_factor

    other_node <- ifelse(from_node %in% c(left_hub, right_hub), to_node, from_node)

    if (other_node %in% shared_nodes) {
      related_edges_left <- which(
        (edge_list[, 1] == left_hub & edge_list[, 2] == other_node) |
          (edge_list[, 1] == other_node & edge_list[, 2] == left_hub)
      )
      related_edges_right <- which(
        (edge_list[, 1] == right_hub & edge_list[, 2] == other_node) |
          (edge_list[, 1] == other_node & edge_list[, 2] == right_hub)
      )

      left_passes <- any(igraph::E(g)$weight[related_edges_left] / edge_width_scale_factor >= threshold_pct)
      right_passes <- any(igraph::E(g)$weight[related_edges_right] / edge_width_scale_factor >= threshold_pct)

      if (left_passes || right_passes) {
        edges_to_keep <- c(edges_to_keep, i)
      }
    } else {
      if (weight_pct >= threshold_pct) {
        edges_to_keep <- c(edges_to_keep, i)
      }
    }
  }

  if (length(edges_to_keep) > 0) {
    igraph::subgraph_from_edges(g, edges_to_keep, delete.vertices = TRUE)
  } else {
    igraph::delete_edges(g, igraph::E(g))
  }
}
