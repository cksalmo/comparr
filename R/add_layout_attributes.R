#' Copy layout coordinates onto graph vertex attributes
#'
#' Internal helper for `plot_directional_analysis()`. Copies a layout
#' matrix's x/y coordinates into `V(g)$x_coord`/`y_coord` vertex attributes
#' (scaled), matching by vertex name.
#'
#' @param g An igraph object.
#' @param layout A layout matrix with rownames matching vertex names.
#' @param scale Multiplier applied to the layout coordinates before storing.
#'
#' @return `g` with `x_coord`/`y_coord` vertex attributes added.
#' @noRd
add_layout_attributes <- function(g, layout, scale = 200) {
  node_names <- igraph::V(g)$name
  layout_nodes <- rownames(layout)

  matching_nodes <- intersect(node_names, layout_nodes)

  if (length(matching_nodes) == 0) {
    warning("No matching nodes between graph and layout")
    return(g)
  }

  igraph::V(g)$x_coord <- NA
  igraph::V(g)$y_coord <- NA

  for (node in matching_nodes) {
    node_idx <- which(igraph::V(g)$name == node)
    igraph::V(g)$x_coord[node_idx] <- layout[node, 1] * scale
    igraph::V(g)$y_coord[node_idx] <- layout[node, 2] * scale
  }

  g
}
