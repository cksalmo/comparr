#' Create and apply a custom Cytoscape style for three-panel connectome networks
#'
#' A richer styling pass than [apply_basic_cytoscape_style()]: sizes nodes by
#' `super_class`, enlarges the coi hub nodes, optionally offsets the hubs
#' horizontally, maps edge width to a weight column, optionally maps arrow
#' shape by neurotransmitter, and re-applies coordinate mapping (via
#' [apply_coordinate_mapping()]).
#'
#' @param networks Named list of network SUIDs (`outward`, `inward`,
#'   `reciprocal`), e.g. from [export_directional_graphs_to_cytoscape()]'s return value.
#' @param coi Cell type of interest (hub nodes: `paste0(coi, "F"/"M")`).
#' @param style_name Name for the new style.
#' @param class_sizes Named numeric vector of node sizes by `super_class`.
#' @param hub_size Size for hub (coi F/M) nodes.
#' @param font_size Font size for all nodes.
#' @param node_shape Node shape (default `"ELLIPSE"`).
#' @param node_width Optional explicit node width (used with `node_height` instead of `class_sizes`).
#' @param node_height Optional explicit node height (used with `node_width` instead of `class_sizes`).
#' @param hub_x_offset If you want to move the F and M hub nodes (i.e. coi) outward some.
#' @param weight_col Edge attribute to use for width scaling.
#' @param width_range `c(min_width, max_width)` for edge width mapping.
#' @param weight_range `c(min_weight, max_weight)`; auto-detected if `NULL`.
#' @param nt_consensus Neurotransmitter consensus table (optional, enables arrow-shape-by-nt mapping).
#' @param base_style Style to copy from (default `"default"`).
#'
#' @return The style name, invisibly.
#'
#' @examples
#' \dontrun{
#' apply_sc_comparison_style(cytoscape_networks, coi = "DNp13", font_size = 8)
#' }
#'
#' @export
apply_sc_comparison_style <- function(networks,
                                       coi,
                                       style_name      = paste0(coi, "_style"),
                                       class_sizes     = c("MN" = 80, "DN" = 80,
                                                           "IN" = 50, "AN" = 50,
                                                           "SN" = 50, "SA" = 50),
                                       hub_size        = 150,
                                       font_size       = 12,
                                       node_shape      = "ELLIPSE",
                                       node_width      = NULL,
                                       node_height     = NULL,
                                       hub_x_offset    = 0,
                                       weight_col      = "weight",
                                       width_range     = c(1, 15),
                                       weight_range    = NULL,
                                       nt_consensus    = NULL,
                                       base_style      = "default") {

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  net_suids <- networks[c("outward", "inward", "reciprocal")]

  RCy3::copyVisualStyle(base_style, style_name)
  cat("Created style '", style_name, "' from '", base_style, "'\n", sep = "")

  # Remove font size mapping from base_style
  tryCatch({
    RCy3::deleteStyleMapping(
      style.name    = style_name,
      visual.prop   = "NODE_LABEL_FONT_SIZE"
    )
  }, error = function(e) NULL)  # silently ignore if no mapping exists

  # Set new font size
  RCy3::setNodeFontSizeDefault(font_size, style.name = style_name)

  # Set node shape
  RCy3::setNodeShapeDefault(node_shape, style.name = style_name)

  # Set node dimensions
  if (!is.null(node_width) && !is.null(node_height)) {
    RCy3::setNodeWidthMapping(
      table.column        = "super_class",
      table.column.values = names(class_sizes),
      widths              = rep(node_width, length(class_sizes)),
      mapping.type        = "discrete",
      style.name          = style_name
    )
    RCy3::setNodeHeightMapping(
      table.column        = "super_class",
      table.column.values = names(class_sizes),
      heights             = rep(node_height, length(class_sizes)),
      mapping.type        = "discrete",
      style.name          = style_name
    )
  } else {
    RCy3::setNodeSizeMapping(
      table.column        = "super_class",
      table.column.values = names(class_sizes),
      sizes               = unname(class_sizes),
      mapping.type        = "discrete",
      style.name          = style_name
    )
  }


  if (is.null(weight_range)) {
    edge_tbl     <- RCy3::getTableColumns(
      table   = "edge",
      columns = weight_col,
      network = net_suids[[1]]
    )
    w            <- edge_tbl[[weight_col]]
    weight_range <- c(min(w, na.rm = TRUE), max(w, na.rm = TRUE))
    cat("  Auto-detected weight range: [", weight_range[1],
        ", ", weight_range[2], "]\n", sep = "")
  }

  RCy3::setEdgeLineWidthMapping(
    table.column        = weight_col,
    table.column.values = weight_range,
    widths              = width_range,
    mapping.type        = "continuous",
    style.name          = style_name
  )

  # Arrow shape mapping by neurotransmitter
  if (!is.null(nt_consensus)) {

    edge_table <- RCy3::getTableColumns(
      table   = "edge",
      columns = "nt",
      network = net_suids[[1]]
    )

    if ("nt" %in% colnames(edge_table)) {

      unique_nts <- unique(edge_table$nt)
      unique_nts[is.na(unique_nts) | unique_nts == ""] <- "unknown"

      nt_shape_map <- c(
        "gaba"          = "T",
        "glutamate"     = "T",
        "acetylcholine" = "DELTA",
        "serotonin"     = "OPEN_HALF_CIRCLE",
        "dopamine"      = "OPEN_HALF_CIRCLE",
        "histamine"     = "OPEN_HALF_CIRCLE",
        "tyramine"      = "OPEN_HALF_CIRCLE",
        "unknown"       = "CIRCLE",
        "unclear"       = "CIRCLE"
      )

      nt_values    <- tolower(unique_nts)
      arrow_shapes <- ifelse(
        nt_values %in% names(nt_shape_map),
        nt_shape_map[nt_values],
        "CIRCLE"
      )

      RCy3::setEdgeTargetArrowShapeMapping(
        table.column        = "nt",
        table.column.values = nt_values,
        shapes              = arrow_shapes,
        default.shape       = "ARROW",
        style.name          = style_name
      )

      cat("  Arrow shapes mapped by neurotransmitter\n")

    } else {
      cat("  Warning: 'nt' edge attribute not found, skipping arrowhead mapping and defaulting to ARROW tip\n")
    }
  }


  hub_nodes <- c(paste0(coi, "F"), paste0(coi, "M"))

  for (net in net_suids) {

    tryCatch({
      RCy3::setNodeSizeBypass(
        node.names = hub_nodes,
        new.sizes  = hub_size,
        network    = net
      )
    }, error = function(e) {
      cat("  Warning: hub bypass failed for SUID", net,
          "-", conditionMessage(e), "\n")
    })
  }

  for (net in net_suids) {

    RCy3::setVisualStyle(style_name, network = net)

    tryCatch({
      RCy3::setNodeSizeBypass(
        node.names = hub_nodes,
        new.sizes  = hub_size,
        network    = net
      )
    }, error = function(e) {
      cat("  Warning: hub bypass failed for SUID", net,
          "-", conditionMessage(e), "\n")
    })

    # Apply coordinate passthrough mappings
    tryCatch({
      network_name <- RCy3::getNetworkName(suid = net)
      apply_coordinate_mapping(network_name, style_name = style_name)
    }, error = function(e) {
      cat("  Warning: coordinate mapping failed for SUID", net,
          "-", conditionMessage(e), "\n")
    })

    # Hub position offset
    if (hub_x_offset != 0) {
      tryCatch({
        node_tbl <- RCy3::getTableColumns(
          table   = "node",
          columns = c("name", "x_coord"),
          network = net
        )
        f_x <- node_tbl$x_coord[node_tbl$name == paste0(coi, "F")] - hub_x_offset
        m_x <- node_tbl$x_coord[node_tbl$name == paste0(coi, "M")] + hub_x_offset
        RCy3::loadTableData(
          data            = data.frame(name = hub_nodes, x_coord = c(f_x, m_x)),
          data.key.column = "name",
          table           = "node",
          network         = net
        )
      }, error = function(e) {
        cat("  Warning: hub position offset failed for SUID", net,
            "-", conditionMessage(e), "\n")
      })
    }
  }

  cat("Style '", style_name, "' applied to all three networks.\n", sep = "")
  invisible(style_name)
}
