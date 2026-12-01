#' Apply an igraph layout to an existing Cytoscape network via direct positioning
#'
#' An alternate way of positioning nodes in Cytoscape, as compared to
#' [apply_coordinate_mapping()]'s passthrough visual-mapping approach: sets
#' node positions directly via `RCy3::setNodePositionBypass()`, matching
#' layout rownames to Cytoscape node names.
#'
#' @param network_name Name of the network in Cytoscape.
#' @param layout A layout matrix with node names as rownames.
#' @param scale Scale factor applied to the layout coordinates.
#'
#' @return The network SUID, invisibly.
#'
#' @examples
#' \dontrun{
#' apply_layout_to_cytoscape("DNp13_Inputs", results$directional_graphs$layout_inward)
#' }
#'
#' @export
apply_layout_to_cytoscape <- function(network_name, layout, scale = 200) {

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  # Get the network SUID by name
  all_networks <- RCy3::getNetworkList()

  if (!network_name %in% all_networks) {
    stop("Network '", network_name, "' not found. Available networks: ",
         paste(all_networks, collapse = ", "))
  }

  network_suid <- RCy3::getNetworkSuid(network_name)

  cat("Applying layout to network:", network_name, "(SUID:", network_suid, ")\n")

  # Get nodes in the Cytoscape network
  graph_nodes <- RCy3::getTableColumns(table = "node", network = network_suid)$name
  layout_nodes <- rownames(layout)

  cat("  Graph has", length(graph_nodes), "nodes\n")
  cat("  Layout has", length(layout_nodes), "nodes\n")

  # Find matching nodes
  matching_nodes <- intersect(layout_nodes, graph_nodes)
  cat("  Matching:", length(matching_nodes), "nodes\n")

  if (length(matching_nodes) == 0) {
    stop("No matching nodes found!")
  }

  # Filter layout to matching nodes
  layout_filtered <- layout[matching_nodes, , drop = FALSE]

  # Create position dataframe
  positions <- data.frame(
    name = rownames(layout_filtered),
    x = layout_filtered[, 1] * scale,
    y = layout_filtered[, 2] * scale,
    stringsAsFactors = FALSE
  )

  cat("  Setting positions for", nrow(positions), "nodes...\n")

  # Apply positions
  RCy3::setNodePositionBypass(node.names = positions$name,
                              new.x.locations = positions$x,
                              new.y.locations = positions$y,
                              network = network_suid)

  cat("  Done! Layout applied.\n")

  return(invisible(network_suid))
}
