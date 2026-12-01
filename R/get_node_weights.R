#' Sum per-neighbor edge weights for one hub
#'
#' Internal helper for [run_three_panel_comparison()]. For the hub on the
#' given side, sums edge weights (undoing `edge_width_scale_factor`) to each
#' non-hub neighbor, returning a data frame sorted descending by weight.
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`
#'   and a `weight` edge attribute.
#' @param coi Cell type of interest (hub prefix).
#' @param side `"left"` (female hub) or `"right"` (male hub).
#' @param edge_width_scale_factor Divisor used to convert edge weights back to percentages.
#'
#' @return A data frame with `node` and `weight` columns, sorted descending by weight.
#' @noRd
get_node_weights <- function(g, coi, side = "left", edge_width_scale_factor) {
  if (igraph::ecount(g) == 0) return(data.frame(node = character(0), weight = numeric(0)))

  hub <- paste0(coi, ifelse(side == "left", "F", "M"))
  other_hub <- paste0(coi, ifelse(side == "left", "M", "F"))

  edge_list <- igraph::as_edgelist(g)
  hub_edges <- which(edge_list[, 1] == hub | edge_list[, 2] == hub)

  node_weights <- list()

  for (edge_idx in hub_edges) {
    from_node <- edge_list[edge_idx, 1]
    to_node <- edge_list[edge_idx, 2]
    weight <- (igraph::E(g)$weight[edge_idx]) / edge_width_scale_factor

    if (from_node == hub && to_node != other_hub) {
      other_node <- to_node
    } else if (to_node == hub && from_node != other_hub) {
      other_node <- from_node
    } else {
      next
    }

    if (other_node %in% names(node_weights)) {
      node_weights[[other_node]] <- node_weights[[other_node]] + weight
    } else {
      node_weights[[other_node]] <- weight
    }
  }

  if (length(node_weights) > 0) {
    df <- data.frame(
      node = names(node_weights),
      weight = unlist(node_weights),
      stringsAsFactors = FALSE
    )
    df[order(df$weight, decreasing = TRUE), ]
  } else {
    data.frame(node = character(0), weight = numeric(0))
  }
}
