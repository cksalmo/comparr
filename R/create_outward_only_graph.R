#' Subgraph of edges directed outward from the coi hubs
#'
#' Internal helper for [run_three_panel_comparison()]. Subgraph of edges
#' going from the coi hubs outward to other nodes. If `reciprocal_filter =
#' TRUE`, excludes edges that are part of a reciprocal (bidirectional) pair.
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param coi Cell type of interest (hub prefix).
#' @param reciprocal_filter If `TRUE`, exclude edges that are part of a
#'   reciprocal pair (see `.find_reciprocal_pairs()`).
#'
#' @return An igraph subgraph.
#' @noRd
create_outward_only_graph <- function(g, coi, reciprocal_filter = FALSE) {
  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")
  hubs <- c(left_hub, right_hub)

  edge_list <- igraph::as_edgelist(g)
  reciprocal_edges <- .find_reciprocal_pairs(edge_list, hubs)

  outward_edges <- which(edge_list[, 1] %in% hubs & !(edge_list[, 2] %in% hubs))
  outward_only_edges <- setdiff(outward_edges, reciprocal_edges)

  if (reciprocal_filter) {
    if (length(outward_only_edges) > 0) {
      igraph::subgraph_from_edges(g, outward_only_edges, delete.vertices = TRUE)
    } else {
      igraph::delete_edges(g, igraph::E(g))
    }
  } else {
    if (length(outward_edges) > 0) {
      igraph::subgraph_from_edges(g, outward_edges, delete.vertices = TRUE)
    } else {
      igraph::delete_edges(g, igraph::E(g))
    }
  }
}
