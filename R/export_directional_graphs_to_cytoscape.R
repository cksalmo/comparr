#' Export all three directional graphs from analysis results to Cytoscape
#'
#' Exports the outward/inward/reciprocal subgraphs from
#' [run_three_panel_comparison()]'s results as one Cytoscape collection, via
#' [export_graph_to_cytoscape()]. Styling is built once rather than per
#' network, and applied to each of the three networks via
#' [apply_shared_cytoscape_style()] (hub sizing/offset + one `setVisualStyle()`
#' call). Four named styles are checked against
#' `RCy3::getVisualStyleNames()` and built if missing (reused as-is if
#' already present, e.g. from an earlier export this session):
#' `"default_single_cell_type"` is built fully via
#' [build_shared_cytoscape_style()] (edge width/color, arrow shape, node
#' color/label/position, plus its own sizing/shape/font); `"small_circles"`,
#' `"large_circles"`, and `"large_rectangles"` are then layered on top of it
#' via the lighter [layer_cytoscape_style_preset()], which only overrides
#' sizing/shape/font (everything else is identical across all four in this
#' design, so re-doing it would just be redundant work). Only the one
#' selected by `style_preset` is applied to the exported networks; all four
#' remain available to pick from in Cytoscape's Style panel afterward.
#'
#' Styles are designed to be built once per Cytoscape session, because building
#' them via RCy3 is slow; fine-tuning can be done by making new sub-versions in
#' the Cytoscape GUI. Settings that shape a style (`arrow_mode`, `weight_range`,
#' `class_sizes`, etc.) therefore come from the export that first builds it and
#' are ignored on later exports in the session.
#'
#' @param results List returned from [run_three_panel_comparison()].
#' @param coi Cell type of interest (for naming).
#' @param collection_name Name for the collection in Cytoscape.
#' @param apply_style Whether to apply the full visual style (style + layout).
#' @param arrow_mode Arrow shape mode: `"arrow"` (all arrows), `"circle"` (all
#'   circles), or `"by_nt"` (by neurotransmitter: GABA = flat, other = circle, unknown = circle).
#' @param dimorphism_LUT Dimorphism lookup table for node attributes.
#' @param nt_consensus Neurotransmitter consensus table (required if `arrow_mode = "by_nt"`).
#' @param nt_consensus_female Neurotransmitter consensus table for the female hub node.
#' @param nt_consensus_male Neurotransmitter consensus table for the male hub node.
#' @param add_node_attributes Whether to add node attributes (class, dimorphism, nt).
#' @param add_edge_attributes Whether to add edge attributes (nt).
#' @param base_style Style to copy from (default `"default"`).
#' @param class_sizes Named numeric vector of node sizes by `super_class`.
#' @param default_size Size for any `super_class` value not listed in
#'   `class_sizes` (including blank/untyped `""`) - only applies to the
#'   `"default_single_cell_type"` preset; the other three have their own
#'   fixed `default_size`.
#' @param node_shape Node shape (default `"ELLIPSE"`).
#' @param node_width Optional explicit node width (used with `node_height` instead of `class_sizes`).
#' @param node_height Optional explicit node height (used with `node_width` instead of `class_sizes`).
#' @param font_size Node label font size.
#' @param weight_col Edge attribute to use for width scaling.
#' @param width_range `c(min_width, max_width)` for edge width mapping.
#' @param weight_range `c(min_weight, max_weight)` for edge width mapping's data domain.
#'   If `NULL` (the default), auto-detected from the actual `weight_col` values across
#'   all three igraph objects in `results$directional_graphs` - computed directly from
#'   that data, with no live Cytoscape query involved.
#' @param hub_size Size for hub (coi F/M) nodes. Only used to build the
#'   `"default_single_cell_type"` preset - ignored for the other three (fixed) presets.
#' @param hub_x_offset If you want to move the F and M hub nodes (i.e. coi)
#'   outward some. Same caveat as `hub_size` above.
#' @param style_preset Which of the four styles this call ensures exist (see
#'   below) to actually apply to the three exported networks: one of
#'   `"default_single_cell_type"` (default), `"small_circles"`,
#'   `"large_circles"`, or `"large_rectangles"`. All four are checked against
#'   `RCy3::getVisualStyleNames()`; any that don't already exist in Cytoscape
#'   are built (via [build_shared_cytoscape_style()], never
#'   [apply_sc_comparison_style()]), and any that do are reused as-is, not
#'   rebuilt. Named directly as their preset name with no `coi` prefix (since
#'   none of them actually depend on `coi` - only the per-network hub bypass
#'   in [apply_shared_cytoscape_style()] does), so all four are available to
#'   pick from in Cytoscape's Style panel afterward regardless of which one
#'   this call applies. `"default_single_cell_type"` uses this function's own
#'   top-level `class_sizes`/`font_size`/etc. parameters; the other three use
#'   fixed presets.
#'
#' @return A list of network SUIDs (`outward`, `inward`, `reciprocal`, `collection`).
#'
#' @examples
#' \dontrun{
#' export_directional_graphs_to_cytoscape(results, coi = "DNp13")
#' }
#'
#' @export
export_directional_graphs_to_cytoscape <- function(results,
                                                     coi,
                                                     collection_name = NULL,
                                                     apply_style = TRUE,
                                                     arrow_mode = "arrow",
                                                     dimorphism_LUT = NULL,
                                                     nt_consensus = NULL,
                                                     nt_consensus_female = NULL,
                                                     nt_consensus_male = NULL,
                                                     add_node_attributes = TRUE,
                                                     add_edge_attributes = TRUE,
                                                     base_style = "default",
                                                     class_sizes = c("MN" = 80, "DN" = 80,
                                                                     "IN" = 80, "AN" = 80,
                                                                     "SN" = 80, "SA" = 80,
                                                                     "EN" = 80, "VC" = 80,
                                                                     "Other" = 80, "OTHER" = 80),
                                                     default_size = 80,
                                                     node_shape = "ELLIPSE",
                                                     node_width = NULL,
                                                     node_height = NULL,
                                                     font_size = 12,
                                                     weight_col = "weight",
                                                     width_range = c(1, 100),
                                                     weight_range = NULL,
                                                     hub_size = 120,
                                                     hub_x_offset = 0,
                                                     style_preset = "default_single_cell_type") {

  # Validate arrow_mode
  if (!arrow_mode %in% c("arrow", "circle", "by_nt")) {
    stop("arrow_mode must be one of: 'arrow', 'circle', or 'by_nt'")
  }

  # Validate style_preset
  if (!style_preset %in% c("default_single_cell_type", "small_circles", "large_circles", "large_rectangles")) {
    stop("style_preset must be one of: 'default_single_cell_type', 'small_circles', 'large_circles', 'large_rectangles'")
  }

  # Check for required nt_consensus if using by_nt mode
  if (arrow_mode == "by_nt" && is.null(nt_consensus)) {
    stop("nt_consensus is required when arrow_mode = 'by_nt'")
  }

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  RCy3::cytoscapePing()

  # Set collection name if not provided
  if (is.null(collection_name)) {
    collection_name <- paste0(coi, "_Analysis")
  }

  cat("\n================================\n")
  cat("Exporting to Cytoscape\n")
  cat("Collection:", collection_name, "\n")
  cat("Arrow mode:", arrow_mode, "\n")
  cat("================================\n\n")

  # Extract the directional graphs from results
  g_outward <- results$directional_graphs$outward
  g_inward <- results$directional_graphs$inward
  g_reciprocal <- results$directional_graphs$reciprocal

  # Add a scaled_weight column - this is the column you will alter in cytoscape
  # That way "weight" is left alone for reference
  igraph::E(g_outward)$weight_scaled <- igraph::E(g_outward)$weight
  igraph::E(g_inward)$weight_scaled <- igraph::E(g_inward)$weight
  igraph::E(g_reciprocal)$weight_scaled <- igraph::E(g_reciprocal)$weight

  # Export each graph with attributes
  suid_outward <- export_graph_to_cytoscape(
    g_outward,
    network_name = paste0(coi, "_Outputs"),
    layout = NULL,
    collection_name = collection_name,
    add_node_attributes = add_node_attributes,
    add_edge_attributes = add_edge_attributes,
    dimorphism_LUT = dimorphism_LUT,
    nt_consensus = nt_consensus,
    nt_consensus_female = nt_consensus_female,
    nt_consensus_male = nt_consensus_male,
    coi = coi
  )

  suid_inward <- export_graph_to_cytoscape(
    g_inward,
    network_name = paste0(coi, "_Inputs"),
    layout = NULL,
    collection_name = collection_name,
    add_node_attributes = add_node_attributes,
    add_edge_attributes = add_edge_attributes,
    dimorphism_LUT = dimorphism_LUT,
    nt_consensus = nt_consensus,
    nt_consensus_female = nt_consensus_female,
    nt_consensus_male = nt_consensus_male,
    coi = coi
  )

  suid_reciprocal <- export_graph_to_cytoscape(
    g_reciprocal,
    network_name = paste0(coi, "_Reciprocal"),
    layout = NULL,
    collection_name = collection_name,
    add_node_attributes = add_node_attributes,
    add_edge_attributes = add_edge_attributes,
    dimorphism_LUT = dimorphism_LUT,
    nt_consensus = nt_consensus,
    nt_consensus_female = nt_consensus_female,
    nt_consensus_male = nt_consensus_male,
    coi = coi
  )

  # Apply the full style (colors/shapes/sizes/labels/layout) in one pass, if requested
  if (apply_style) {

    # Each of the styles built in this function is designed to be built once per
    # Cytoscape session. Building styles via RCy3 is slow, so we build once and
    # reuse them by name on later exports; fine-tuning can be done by making new
    # sub-versions of the styles inside the Cytoscape GUI. Settings that shape a
    # style (arrow_mode, weight_range, class_sizes, etc.) therefore come from the
    # export that first builds it and are ignored on later exports in the session.

    # None of the style content (colors/shapes/sizes/labels/position rule) or
    # any of the four presets below actually depend on coi - only the
    # per-network hub bypass in apply_shared_cytoscape_style() does. So each
    # preset is named plainly (no coi prefix) and, once built, is reusable
    # for every future export regardless of coi - built at most once ever
    # per Cytoscape session, not once per export.
    # Note: an explicit "" = <value> entry in a class_sizes vector is not
    # valid R syntax (c() rejects a zero-length argument name) - blank/
    # untyped super_class nodes are sized via default_size instead, passed
    # separately to build_shared_cytoscape_style()/layer_cytoscape_style_preset().
    style_presets <- list(
      default_single_cell_type = list(
        class_sizes = class_sizes, default_size = default_size, node_shape = node_shape,
        node_width = node_width, node_height = node_height,
        font_size = font_size, hub_size = hub_size, hub_x_offset = hub_x_offset
      ),
      small_circles = list(
        class_sizes = c("MN" = 175, "DN" = 175, "IN" = 175, "AN" = 175,
                        "SN" = 175, "SA" = 175, "EN" = 175, "VC" = 175,
                        "OTHER" = 175, "Other" = 175),
        default_size = 175,
        hub_size = 300, font_size = 50, node_shape = "ELLIPSE",
        node_width = 175, node_height = 175, hub_x_offset = 0
      ),
      large_circles = list(
        class_sizes = c("MN" = 400, "DN" = 400, "IN" = 400, "AN" = 400,
                        "SN" = 400, "SA" = 400, "EN" = 400, "VC" = 400,
                        "OTHER" = 400, "Other" = 400),
        default_size = 400,
        hub_size = 500, font_size = 70, node_shape = "ELLIPSE",
        node_width = 400, node_height = 400, hub_x_offset = 0
      ),
      large_rectangles = list(
        class_sizes = c("MN" = 350, "DN" = 350, "IN" = 350, "AN" = 350,
                         "SN" = 350, "SA" = 350, "EN" = 350, "VC" = 350,
                        "OTHER" = 350, "Other" = 350),
        default_size = 350,
        hub_size = 425, font_size = 70, node_shape = "ROUND_RECTANGLE",
        node_width = 500, node_height = 300, hub_x_offset = 300
      )
    )

    existing_styles <- RCy3::getVisualStyleNames()

    # Build "default_single_cell_type" fully first - edge width/color, arrow
    # shape, node color/label/position, plus its own sizing/shape/font. The
    # other three presets only differ in sizing/shape/font (arrow_mode,
    # weight_col/width_range/weight_range, edge/node color, label, and
    # position are identical across all four in this design), so they're
    # layered on top of this already-built style instead of rebuilding
    # everything from scratch. If a style with this exact name already
    # exists in Cytoscape (e.g. from an earlier export this session), it's
    # reused as-is instead of rebuilding it.
    base_preset <- style_presets[["default_single_cell_type"]]

    if ("default_single_cell_type" %in% existing_styles) {
      cat("\nStyle 'default_single_cell_type' already exists - reusing it.\n")

    } else {

      # Auto-detect weight_range directly from the igraph edge data already
      # in hand - no live Cytoscape network needs to exist yet for this.
      # Only needed if something is actually going to be built.
      # Known edge case: all four styles are normally built together, so this
      # covers them all. If "default_single_cell_type" already exists but
      # another style doesn't (e.g. deleted in the GUI, or an interrupted
      # export), this is skipped and weight_range reaches
      # layer_cytoscape_style_preset() as NULL. RCy3 then auto-scales edge
      # width from the current network alone, not all three graphs.
      if (is.null(weight_range)) {
        all_weights <- c(
          igraph::edge_attr(g_outward, weight_col),
          igraph::edge_attr(g_inward, weight_col),
          igraph::edge_attr(g_reciprocal, weight_col)
        )
        weight_range <- range(all_weights, na.rm = TRUE)
        cat("  Auto-detected weight range from igraph data: [", weight_range[1],
            ", ", weight_range[2], "]\n", sep = "")
      }

      cat("\nBuilding style 'default_single_cell_type'...\n")

      build_shared_cytoscape_style(
        "default_single_cell_type",
        arrow_mode = arrow_mode,
        has_nt = !is.null(nt_consensus),
        base_style = base_style,
        class_sizes = base_preset$class_sizes,
        default_size = base_preset$default_size,
        node_shape = base_preset$node_shape,
        node_width = base_preset$node_width,
        node_height = base_preset$node_height,
        font_size = base_preset$font_size,
        weight_col = weight_col,
        width_range = width_range,
        weight_range = weight_range
      )
    }

    for (preset_name in setdiff(names(style_presets), "default_single_cell_type")) {

      if (preset_name %in% existing_styles) {
        cat("\nStyle '", preset_name, "' already exists - reusing it.\n", sep = "")
        next
      }

      preset <- style_presets[[preset_name]]

      cat("\nLayering style '", preset_name, "' on top of 'default_single_cell_type'...\n", sep = "")

      layer_cytoscape_style_preset(
        preset_name,
        base_style = "default_single_cell_type",
        class_sizes = preset$class_sizes,
        default_size = preset$default_size,
        node_shape = preset$node_shape,
        node_width = preset$node_width,
        node_height = preset$node_height,
        font_size = preset$font_size,
        weight_col = weight_col,
        width_range = width_range,
        weight_range = weight_range,
        arrow_mode = arrow_mode,
        has_nt = !is.null(nt_consensus)
      )
    }

    # Apply only the one selected by style_preset to the actual networks
    style_name <- style_preset
    preset <- style_presets[[style_preset]]

    cat("\nApplying style '", style_name, "' to each network...\n", sep = "")

    for (suid in c(suid_outward, suid_inward, suid_reciprocal)) {
      apply_shared_cytoscape_style(suid, coi, style_name = style_name,
                                   hub_size = preset$hub_size,
                                   hub_x_offset = preset$hub_x_offset)
    }
  }

  cat("\n================================\n")
  cat("Export complete!\n")
  cat("================================\n\n")
  cat("Networks created:\n")
  cat("  - Outward (SUID:", suid_outward, ")\n")
  cat("  - Inward (SUID:", suid_inward, ")\n")
  cat("  - Reciprocal (SUID:", suid_reciprocal, ")\n\n")

  # Return SUIDs
  return(invisible(list(
    outward = suid_outward,
    inward = suid_inward,
    reciprocal = suid_reciprocal,
    collection = collection_name
  )))
}
