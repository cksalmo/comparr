#' Scale edge width consistently across a batch of Cytoscape networks
#'
#' Computes the shared min/max of an edge weight column across several
#' networks (e.g. the outward/inward/reciprocal collection returned by
#' [export_directional_graphs_to_cytoscape()]) and applies one continuous
#' edge-width mapping using that shared range, so edge widths are comparable
#' across all of them.
#'
#' @param networks The list of network SUIDs, e.g. from
#'   [export_directional_graphs_to_cytoscape()]'s return value.
#' @param style_name Style currently applied to those networks.
#' @param weight_col Edge attribute column to scale by.
#' @param min_width Minimum edge width for scaling.
#' @param max_width Maximum edge width for scaling.
#'
#' @return `NULL`, invisibly; called for its side effect on the Cytoscape style.
#'
#' @examples
#' \dontrun{
#' scale_edge_width_cytoscape(
#'   networks = cytoscape_networks,
#'   style_name = style_name,
#'   weight_col = "weight",
#'   min_width = 1,
#'   max_width = 15
#' )
#' }
#'
#' @export
scale_edge_width_cytoscape <- function(networks, style_name,
                                        weight_col = "weight",
                                        min_width = 1,
                                        max_width = 20) {

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  all_weights <- unlist(lapply(networks, function(suid) {
    RCy3::getTableColumns(table = "edge", network = suid)[[weight_col]]
  }))

  min_weight <- min(all_weights, na.rm = TRUE)
  max_weight <- max(all_weights, na.rm = TRUE)

  RCy3::setEdgeLineWidthMapping(
    table.column = weight_col,
    table.column.values = c(min_weight, max_weight),
    widths = c(min_width, max_width),
    mapping.type = "continuous",
    style.name = style_name,
    network = networks[[1]]
  )
}
