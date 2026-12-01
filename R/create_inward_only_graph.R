#' Subgraph of edges directed inward to the coi hubs
#'
#' Internal helper for [run_three_panel_comparison()]. Subgraph of edges
#' going from other nodes inward to the coi hubs. If `reciprocal_filter =
#' TRUE`, excludes edges that are part of a reciprocal (bidirectional) pair.
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param coi Cell type of interest (hub prefix).
#' @param reciprocal_filter If `TRUE`, exclude edges that are part of a
#'   reciprocal pair (see `.find_reciprocal_pairs()`).
#'
#' @return An igraph subgraph.
#' @noRd
create_inward_only_graph <- function(g, coi, reciprocal_filter = FALSE) {
  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")
  hubs <- c(left_hub, right_hub)

  edge_list <- igraph::as_edgelist(g)
  reciprocal_edges <- .find_reciprocal_pairs(edge_list, hubs)

  inward_edges <- which(!(edge_list[, 1] %in% hubs) & edge_list[, 2] %in% hubs)
  inward_only_edges <- setdiff(inward_edges, reciprocal_edges)

  if (reciprocal_filter) {
    if (length(inward_only_edges) > 0) {
      igraph::subgraph_from_edges(g, inward_only_edges, delete.vertices = TRUE)
    } else {
      igraph::delete_edges(g, igraph::E(g))
    }
  } else {
    if (length(inward_edges) > 0) {
      igraph::subgraph_from_edges(g, inward_edges, delete.vertices = TRUE)
    } else {
      igraph::delete_edges(g, igraph::E(g))
    }
  }
}
