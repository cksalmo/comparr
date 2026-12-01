#' Set edge/arrow color and arrow shape by neurotransmitter
#'
#' Shared implementation used by [build_shared_cytoscape_style()] and
#' [layer_cytoscape_style_preset()]. Applied explicitly in both places rather
#' than relied upon via `RCy3::copyVisualStyle()` inheritance, since that
#' doesn't reliably carry these particular edge/arrow mappings over into a
#' copied style.
#'
#' @param style_name Style to apply the mappings to.
#'
#' @return `NULL`, invisibly; called for its side effect on the Cytoscape style.
#' @noRd
.apply_nt_edge_styling <- function(style_name) {

  cat("    - Setting edge/arrow color and arrow shape by neurotransmitter:\n")
  cat("      GABA/Glutamate -> black, Acetylcholine -> green, all others -> light gray\n")
  cat("      GABA/Glutamate -> T (flat), Acetylcholine -> DELTA,\n")
  cat("      Serotonin/Octopamine/Dopamine/Histamine/Tyramine -> OPEN_HALF_CIRCLE, Unknown -> CIRCLE\n")

  # Fixed domains of known NT categories - not derived from any specific
  # network's observed values, so these mappings are network-independent. An
  # empty-string nt value isn't a valid c() element name (R rejects a
  # zero-length argument name), so unmapped/empty values are handled by
  # default.shape/default.color instead of an explicit "" entry.
  nt_shape_map <- c(
    "gaba"         = "T",
    "glutamate"    = "T",
    "acetylcholine"= "DELTA",
    "serotonin"    = "OPEN_HALF_CIRCLE",
    "octopamine"   = "OPEN_HALF_CIRCLE",
    "dopamine"     = "OPEN_HALF_CIRCLE",
    "histamine"    = "OPEN_HALF_CIRCLE",
    "tyramine"     = "OPEN_HALF_CIRCLE",
    "unknown"      = "CIRCLE",
    "unclear"      = "CIRCLE"
  )
  nt_color_map <- c(
    "gaba"         = "#000000",
    "glutamate"    = "#000000",
    "acetylcholine"= "#029902",
    "serotonin"    = "#c8c8c8",
    "octopamine"   = "#c8c8c8",
    "dopamine"     = "#c8c8c8",
    "histamine"    = "#c8c8c8",
    "tyramine"     = "#c8c8c8",
    "unknown"      = "#c8c8c8",
    "unclear"      = "#c8c8c8"
  )

  RCy3::setEdgeColorMapping(
    table.column = "nt",
    table.column.values = names(nt_color_map),
    colors = unname(nt_color_map),
    mapping.type = "discrete",
    default.color = "#c8c8c8",
    style.name = style_name
  )
  RCy3::setEdgeTargetArrowColorMapping(
    table.column = "nt",
    table.column.values = names(nt_color_map),
    colors = unname(nt_color_map),
    mapping.type = "discrete",
    default.color = "#c8c8c8",
    style.name = style_name
  )
  RCy3::setEdgeTargetArrowShapeMapping(
    table.column = "nt",
    table.column.values = names(nt_shape_map),
    shapes = unname(nt_shape_map),
    default.shape = "CIRCLE",
    style.name = style_name
  )

  invisible(NULL)
}
