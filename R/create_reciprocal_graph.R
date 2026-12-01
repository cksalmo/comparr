#' Subgraph of reciprocal edges touching the coi hubs
#'
#' Internal helper for [run_three_panel_comparison()]. Subgraph containing
#' only reciprocal (bidirectional) edges touching the coi hubs.
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param coi Cell type of interest (hub prefix).
#'
#' @return An igraph subgraph.
#' @noRd
create_reciprocal_graph <- function(g, coi) {
  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")
  hubs <- c(left_hub, right_hub)

  edge_list <- igraph::as_edgelist(g)
  reciprocal_edges <- .find_reciprocal_pairs(edge_list, hubs)

  if (length(reciprocal_edges) > 0) {
    igraph::subgraph_from_edges(g, reciprocal_edges, delete.vertices = TRUE)
  } else {
    igraph::delete_edges(g, igraph::E(g))
  }
}
