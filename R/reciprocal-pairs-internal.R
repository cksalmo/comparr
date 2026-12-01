#' Identify reciprocal (bidirectional) edge pairs touching given hubs
#'
#' Shared implementation used by `create_outward_only_graph()`,
#' `create_inward_only_graph()`, and `create_reciprocal_graph()` - all three
#' need to identify reciprocal (bidirectional) edge pairs touching the coi
#' hubs; this used to be duplicated verbatim in all three functions.
#'
#' @param edge_list A two-column character matrix as returned by
#'   `igraph::as_edgelist()`.
#' @param hubs Character vector of hub vertex names; only edges touching at
#'   least one hub are considered.
#'
#' @return Integer vector of row indices (into `edge_list`) that are part of a reciprocal pair.
#' @noRd
.find_reciprocal_pairs <- function(edge_list, hubs) {
  reciprocal_edges <- c()
  used_edges <- c()

  for (i in seq_len(nrow(edge_list))) {
    if (i %in% used_edges) next

    from_node <- edge_list[i, 1]
    to_node <- edge_list[i, 2]

    if (!(from_node %in% hubs) && !(to_node %in% hubs)) next

    reverse_indices <- which(edge_list[, 1] == to_node & edge_list[, 2] == from_node)

    if (length(reverse_indices) > 0) {
      reciprocal_edges <- c(reciprocal_edges, i, reverse_indices[1])
      used_edges <- c(used_edges, i, reverse_indices[1])
    }
  }

  reciprocal_edges
}
