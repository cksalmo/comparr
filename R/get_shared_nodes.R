#' Identify nodes connected to both coi hubs
#'
#' Internal helper for [run_three_panel_comparison()]. Identifies nodes
#' connected to both coi hubs.
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param coi Cell type of interest (hub prefix).
#' @param direction `"input"` (nodes that feed both hubs), `"output"` (nodes
#'   fed by both hubs), or `"both"` (any connection to both hubs).
#'
#' @return Character vector of shared node names.
#' @noRd
get_shared_nodes <- function(g, coi, direction = "both") {
  if (igraph::ecount(g) == 0) return(character(0))

  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")

  edge_list <- igraph::as_edgelist(g)

  if (direction == "input") {
    left_inputs <- unique(edge_list[edge_list[, 2] == left_hub, 1])
    right_inputs <- unique(edge_list[edge_list[, 2] == right_hub, 1])
    left_inputs <- setdiff(left_inputs, c(left_hub, right_hub))
    right_inputs <- setdiff(right_inputs, c(left_hub, right_hub))
    intersect(left_inputs, right_inputs)

  } else if (direction == "output") {
    left_outputs <- unique(edge_list[edge_list[, 1] == left_hub, 2])
    right_outputs <- unique(edge_list[edge_list[, 1] == right_hub, 2])
    left_outputs <- setdiff(left_outputs, c(left_hub, right_hub))
    right_outputs <- setdiff(right_outputs, c(left_hub, right_hub))
    intersect(left_outputs, right_outputs)

  } else {
    left_connected <- unique(c(
      edge_list[edge_list[, 1] == left_hub, 2],
      edge_list[edge_list[, 2] == left_hub, 1]
    ))
    right_connected <- unique(c(
      edge_list[edge_list[, 1] == right_hub, 2],
      edge_list[edge_list[, 2] == right_hub, 1]
    ))
    left_connected <- setdiff(left_connected, c(left_hub, right_hub))
    right_connected <- setdiff(right_connected, c(left_hub, right_hub))
    intersect(left_connected, right_connected)
  }
}
