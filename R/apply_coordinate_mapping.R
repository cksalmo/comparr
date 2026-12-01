#' Map x_coord/y_coord node attributes to Cytoscape's X/Y location
#'
#' Sets up a passthrough visual mapping from a network's `x_coord`/`y_coord`
#' node attributes (as added by the internal three-panel layout pipeline, or
#' by `add_layout_attributes()`) to Cytoscape's `NODE_X_LOCATION`/
#' `NODE_Y_LOCATION` visual properties, and applies the style.
#'
#' @param network_name Name of the network in Cytoscape.
#' @param style_name Optional style name (if `NULL`, uses the network's current style).
#'
#' @return The network SUID, invisibly.
#'
#' @examples
#' \dontrun{
#' apply_coordinate_mapping("DNp13_Outputs")
#' }
#'
#' @export
apply_coordinate_mapping <- function(network_name, style_name = NULL) {

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  # Get the network SUID
  all_networks <- RCy3::getNetworkList()

  if (!network_name %in% all_networks) {
    stop("Network '", network_name, "' not found. Available networks: ",
         paste(all_networks, collapse = ", "))
  }

  network_suid <- RCy3::getNetworkSuid(network_name)

  # Get current style if not specified
  if (is.null(style_name)) {
    style_name <- RCy3::getCurrentStyle()
  }

  cat("Setting up coordinate mapping in style:", style_name, "\n")
  cat("Network:", network_name, "\n")

  RCy3::updateStyleMapping(
    style.name = style_name,
    mapping = RCy3::mapVisualProperty(
      "NODE_X_LOCATION",
      "x_coord",
      "p"
    )
  )

  cat("  X Location mapped to x_coord (passthrough)\n")

  RCy3::updateStyleMapping(
    style.name = style_name,
    mapping = RCy3::mapVisualProperty(
      "NODE_Y_LOCATION",
      "y_coord",
      "p"
    )
  )

  cat("  Y Location mapped to y_coord (passthrough)\n")

  # Apply the style to the network
  RCy3::setVisualStyle(style_name, network = network_suid)

  cat("Done! Mapping applied.\n")

  return(invisible(network_suid))
}
