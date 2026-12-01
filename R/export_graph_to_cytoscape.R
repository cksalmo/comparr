#' Export a single graph to Cytoscape
#'
#' Creates a Cytoscape network from an igraph object, optionally adding
#' dimorphism/class node attributes (via [add_attributes()]) and
#' neurotransmitter node/edge attributes (via [add_nt_attribute()]) before
#' export. Requires a running Cytoscape desktop application and the `RCy3`
#' package.
#'
#' @param g igraph object to export.
#' @param network_name Name for the network in Cytoscape.
#' @param layout Optional layout matrix (currently unused - positioning is
#'   applied separately via [apply_coordinate_mapping()] or
#'   [apply_layout_to_cytoscape()] after network creation).
#' @param collection_name Name for the collection in Cytoscape (groups related networks).
#' @param add_node_attributes Whether to add node attributes (dimorphism, class).
#' @param add_edge_attributes Whether to add edge attributes (nt).
#' @param dimorphism_LUT Dimorphism lookup table (required if `add_node_attributes = TRUE`).
#' @param nt_consensus Neurotransmitter consensus table (optional, for general NT attributes).
#'   Also used as a fallback for hub nt lookup if `nt_consensus_female`/`nt_consensus_male`
#'   aren't supplied - see below.
#' @param nt_consensus_female Neurotransmitter consensus table for the female
#'   hub node (`paste0(coi, "F")`) - optional, only used if `coi` is also given.
#'   Hub node names carry an "F"/"M" suffix, so the plain LUT lookup in
#'   [add_nt_attribute()] never matches them; this (or, if not given, `nt_consensus`
#'   as a fallback, looked up by the plain `coi`) is what actually sets the hub's `nt`.
#' @param nt_consensus_male Neurotransmitter consensus table for the male hub
#'   node (`paste0(coi, "M")`) - optional, only used if `coi` is also given.
#'   Same fallback-to-`nt_consensus` behavior as `nt_consensus_female`.
#' @param coi Cell type of interest (for hub-specific attribute assignment).
#'
#' @return CyNetwork SUID (Cytoscape network identifier).
#'
#' @examples
#' \dontrun{
#' export_graph_to_cytoscape(g, network_name = "MyNetwork")
#' }
#'
#' @export
export_graph_to_cytoscape <- function(g,
                                       network_name = "Network",
                                       layout = NULL,
                                       collection_name = "MyCollection",
                                       add_node_attributes = TRUE,
                                       add_edge_attributes = TRUE,
                                       dimorphism_LUT = NULL,
                                       nt_consensus = NULL,
                                       nt_consensus_female = NULL,
                                       nt_consensus_male = NULL,
                                       coi = NULL) {

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  RCy3::cytoscapePing()

  cat("Exporting", network_name, "to Cytoscape...\n")

  # Add attributes to graph before export if requested
  g_export <- g  # Make a copy to avoid modifying original

  if (add_node_attributes && !is.null(dimorphism_LUT)) {
    cat("  - Adding node attributes (dimorphism, class)...\n")
    g_export <- add_attributes(g_export, dimorphism_LUT)
  }

  if ((add_node_attributes || add_edge_attributes) && !is.null(nt_consensus)) {
    cat("  - Adding neurotransmitter attributes...\n")
    g_export <- add_nt_attribute(g_export, nt_consensus)
  }

  # Hub nodes are named "<coi>F"/"<coi>M", so add_nt_attribute() above never
  # matches them; look up the plain coi instead (shared with the R plots).
  g_export <- .add_hub_nt(g_export, coi, nt_consensus, nt_consensus_female, nt_consensus_male)

  # remove alpha digits from end of hex codes - cytoscape doesn't accept these
  igraph::V(g_export)$color <- ifelse(
    nchar(igraph::V(g_export)$color) == 9,  # #RRGGBBAA = 9 chars including #
    substr(igraph::V(g_export)$color, 1, 7),
    igraph::V(g_export)$color
  )

  # Create network in Cytoscape from igraph object
  network_suid <- RCy3::createNetworkFromIgraph(
    g_export,
    title = network_name,
    collection = collection_name
  )

  # Lock node positions so layout doesn't change
  RCy3::lockNodeDimensions(new.state = TRUE)

  cat("  - Network created with SUID:", network_suid, "\n")

  return(network_suid)
}
