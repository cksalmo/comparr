#' Apply basic visual style to a Cytoscape network
#'
#' Creates and applies a new visual style: edge width by weight, arrow shape
#' by mode, node color (passthrough on `color`, falling back to a discrete
#' `dimorphism` mapping), hub node sizing, and node labels.
#'
#' @param network_suid Cytoscape network SUID.
#' @param coi Cell type of interest.
#' @param arrow_mode Arrow shape mode: `"arrow"`, `"circle"`, or `"by_nt"`.
#' @param has_nt Whether neurotransmitter attributes are present.
#'
#' @return The style name, invisibly.
#'
#' @examples
#' \dontrun{
#' apply_basic_cytoscape_style(network_suid, coi = "DNp13")
#' }
#'
#' @export
apply_basic_cytoscape_style <- function(network_suid,
                                         coi,
                                         arrow_mode = "arrow",
                                         has_nt = FALSE) {

  # Validate arrow_mode
  if (!arrow_mode %in% c("arrow", "circle", "by_nt")) {
    stop("arrow_mode must be one of: 'arrow', 'circle', or 'by_nt'")
  }

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  cat("  - Applying style to network", network_suid, "...\n")

  # Create a new style
  style_name <- paste0("Style_", network_suid)

  # Copy from default style
  RCy3::copyVisualStyle("default", style_name)

  # Set edge properties
  # Edge width based on weight
  RCy3::setEdgeLineWidthMapping(
    table.column = "weight",
    table.column.values = c(0, 100),
    widths = c(1, 10),
    mapping.type = "continuous",
    style.name = style_name,
    network = network_suid
  )

  # Edge color
  RCy3::setEdgeColorDefault("#808080", style.name = style_name)

  # Apply arrow shape based on mode
  if (arrow_mode == "arrow") {
    cat("    - Setting all arrows to ARROW shape\n")
    RCy3::setEdgeTargetArrowShapeDefault("ARROW", style.name = style_name)

  } else if (arrow_mode == "circle") {
    cat("    - Setting all arrows to CIRCLE shape\n")
    RCy3::setEdgeTargetArrowShapeDefault("CIRCLE", style.name = style_name)

  } else if (arrow_mode == "by_nt" && has_nt) {
    cat("    - Setting arrows by neurotransmitter:\n")
    cat("      GABA/Glutamate -> T (flat), Acetylcholine -> DELTA,\n")
    cat("      Serotonin/Dopamine/Histamine/Tyramine -> OPEN_HALF_CIRCLE, Unknown -> CIRCLE\n")

    # Get unique NT values from the network
    edge_table <- RCy3::getTableColumns(table = "edge", network = network_suid)

    if ("nt" %in% colnames(edge_table)) {
      unique_nts <- unique(edge_table$nt)

      unique_nts[is.na(unique_nts) | unique_nts == ""] <- "unknown"

      nt_shape_map <- c(
        "gaba"         = "T",
        "glutamate"    = "T",
        "acetylcholine"= "DELTA",
        "serotonin"    = "OPEN_HALF_CIRCLE",
        "dopamine"     = "OPEN_HALF_CIRCLE",
        "histamine"    = "OPEN_HALF_CIRCLE",
        "tyramine"     = "OPEN_HALF_CIRCLE",
        "unknown"      = "CIRCLE",
        "unclear"      = "CIRCLE"
      )

      nt_values <- tolower(unique_nts)
      arrow_shapes <- ifelse(
        tolower(unique_nts) %in% names(nt_shape_map),
        nt_shape_map[tolower(unique_nts)],
        "CIRCLE"  # default for anything unexpected
      )

      # Apply discrete mapping
      RCy3::setEdgeTargetArrowShapeMapping(
        table.column = "nt",
        table.column.values = nt_values,
        shapes = arrow_shapes,
        default.shape = "ARROW",
        style.name = style_name,
        network = network_suid
      )
    } else {
      cat("      Warning: 'nt' edge attribute not found, using default ARROW\n")
      RCy3::setEdgeTargetArrowShapeDefault("ARROW", style.name = style_name)
    }
  }

  # Node properties
  # Node color based on 'color' attribute (if it exists)
  tryCatch({
    RCy3::setNodeColorMapping(
      table.column = "color",
      table.column.values = NULL,  # Will use actual color values
      mapping.type = "passthrough",
      default.color = "#CCCCCC",
      style.name = style_name,
      network = network_suid
    )
  }, error = function(e) {
    # If color attribute doesn't exist, try mapping by dimorphism
    tryCatch({
      node_table <- RCy3::getTableColumns(table = "node", network = network_suid)

      if ("dimorphism" %in% colnames(node_table)) {
        cat("    - Mapping node colors by dimorphism attribute\n")

        # Define color mapping for dimorphism
        RCy3::setNodeColorMapping(
          table.column = "dimorphism",
          table.column.values = c("Sex Specific", "Potentially Sex Specific",
                                  "Dimorphic", "Homologous"),
          colors = c("#FF6B6B", "#FFA500", "#FF00FF", "#D3D3D3"),
          mapping.type = "discrete",
          default.color = "#D3D3D3",
          style.name = style_name,
          network = network_suid
        )
      } else {
        cat("    - Using default node color (no color or dimorphism attribute)\n")
      }
    }, error = function(e2) {
      cat("    - Using default node color\n")
    })
  })

  # Node size - make hub nodes larger if possible
  hub_left <- paste0(coi, "F")
  hub_right <- paste0(coi, "M")

  # Set default node size
  RCy3::setNodeSizeDefault(40, style.name = style_name)

  # Try to make hub nodes larger using discrete mapping
  tryCatch({
    node_table <- RCy3::getTableColumns(table = "node", network = network_suid)

    if ("name" %in% colnames(node_table)) {
      all_nodes <- node_table$name
      node_sizes <- ifelse(all_nodes %in% c(hub_left, hub_right), 80, 40)

      RCy3::setNodeSizeMapping(
        table.column = "name",
        table.column.values = all_nodes,
        sizes = node_sizes,
        mapping.type = "discrete",
        default.size = 40,
        style.name = style_name,
        network = network_suid
      )
    }
  }, error = function(e) {
    cat("    - Could not set hub node sizes\n")
  })

  # Node label
  RCy3::setNodeLabelMapping(
    table.column = "name",
    style.name = style_name,
    network = network_suid
  )

  # Apply the style
  RCy3::setVisualStyle(style_name, network = network_suid)
}
