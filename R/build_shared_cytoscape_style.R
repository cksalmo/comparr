#' Build a Cytoscape visual style once, for reuse across multiple networks
#'
#' TEST FUNCTION: builds a full Cytoscape visual style - edge width/color,
#' arrow shape, node shape/size/font/color/label, and the `x_coord`/`y_coord`
#' node-position passthrough mapping - as a single unapplied style, without
#' touching any specific network. Every rule here is either a fixed default
#' or a passthrough/discrete mapping over a fixed domain (e.g. `super_class`
#' categories, or the full set of known neurotransmitter categories rather
#' than whatever happens to appear in one particular network), so none of it
#' actually depends on which network it will later be applied to - meaning it
#' only needs to be built once per export, not once per network. This merges
#' in the richer styling options from [apply_sc_comparison_style()] (node
#' shape/size-by-class/font size/custom base style/edge width range) that
#' turned out to be just as network-independent as the original set.
#'
#' Two things from [apply_sc_comparison_style()] are deliberately NOT here,
#' because they genuinely depend on a specific network: hub node sizing and
#' the optional hub x-offset (both per-node overrides, not style rules - see
#' [apply_shared_cytoscape_style()]), and auto-detecting `weight_range` from
#' a live network's actual edge data (dropped entirely - pass an explicit
#' `weight_range`, computed from your igraph edge weights in R before
#' Cytoscape is even involved, if you want it to reflect real data).
#'
#' @param style_name Name for the new style.
#' @param arrow_mode Arrow shape mode: `"arrow"`, `"circle"`, or `"by_nt"`.
#' @param has_nt Whether neurotransmitter attributes are present (only
#'   relevant when `arrow_mode = "by_nt"`).
#' @param base_style Style to copy from (default `"default"`).
#' @param class_sizes Named numeric vector of node sizes by `super_class`.
#' @param default_size Size for any `super_class` value not listed in
#'   `class_sizes` (including blank/untyped `""`) - a named `c(... , "" = x)`
#'   entry isn't valid R syntax (a zero-length argument name errors), so this
#'   is how to size those nodes instead.
#' @param node_shape Node shape (default `"ELLIPSE"`).
#' @param node_width Optional explicit node width (used with `node_height` instead of `class_sizes`).
#' @param node_height Optional explicit node height (used with `node_width` instead of `class_sizes`).
#' @param font_size Node label font size.
#' @param weight_col Edge attribute to use for width scaling.
#' @param width_range `c(min_width, max_width)` for edge width mapping.
#' @param weight_range `c(min_weight, max_weight)` for edge width mapping's data domain.
#'
#' @return The style name, invisibly.
#'
#' @examples
#' \dontrun{
#' build_shared_cytoscape_style("DNp13_style", arrow_mode = "by_nt", has_nt = TRUE)
#' }
#'
#' @export
build_shared_cytoscape_style <- function(style_name,
                                          arrow_mode = "arrow",
                                          has_nt = FALSE,
                                          base_style = "default",
                                          class_sizes = c("MN" = 80, "DN" = 80,
                                                          "IN" = 50, "AN" = 50,
                                                          "SN" = 50, "SA" = 50),
                                          default_size = 40,
                                          node_shape = "ELLIPSE",
                                          node_width = NULL,
                                          node_height = NULL,
                                          font_size = 12,
                                          weight_col = "weight",
                                          width_range = c(1, 10),
                                          weight_range = c(0, 100)) {

  # Validate arrow_mode
  if (!arrow_mode %in% c("arrow", "circle", "by_nt")) {
    stop("arrow_mode must be one of: 'arrow', 'circle', or 'by_nt'")
  }

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  cat("  - Building shared style: ", style_name, " (from '", base_style, "') ...\n", sep = "")

  # Copy from base style
  RCy3::copyVisualStyle(base_style, style_name)

  # Remove any font size mapping inherited from base_style, then set a flat default
  tryCatch({
    RCy3::deleteStyleMapping(style.name = style_name, visual.prop = "NODE_LABEL_FONT_SIZE")
  }, error = function(e) NULL)  # silently ignore if no mapping exists
  RCy3::setNodeFontSizeDefault(font_size, style.name = style_name)

  # Node shape
  RCy3::setNodeShapeDefault(node_shape, style.name = style_name)

  # Node size by super_class - a fixed, known category list (MN/DN/IN/AN/SN/SA),
  # not derived from any specific network's data. default_size covers any
  # super_class value not listed in class_sizes, including blank/untyped ""
  # nodes - c(..., "" = x) isn't valid R syntax (a zero-length argument name
  # errors), so this is how those get sized instead of a vector entry.
  if (!is.null(node_width) && !is.null(node_height)) {
    RCy3::setNodeWidthMapping(
      table.column        = "super_class",
      table.column.values = names(class_sizes),
      widths              = rep(node_width, length(class_sizes)),
      mapping.type        = "discrete",
      default.width       = default_size,
      style.name          = style_name
    )
    RCy3::setNodeHeightMapping(
      table.column        = "super_class",
      table.column.values = names(class_sizes),
      heights             = rep(node_height, length(class_sizes)),
      mapping.type        = "discrete",
      default.height      = default_size,
      style.name          = style_name
    )
  } else {
    RCy3::setNodeSizeMapping(
      table.column        = "super_class",
      table.column.values = names(class_sizes),
      sizes               = unname(class_sizes),
      mapping.type        = "discrete",
      default.size        = default_size,
      style.name          = style_name
    )
  }

  # Edge width - explicit fixed range, no live network inspected. If you want
  # this to reflect actual data, compute weight_range yourself from your
  # igraph edge weights before calling this.
  RCy3::setEdgeLineWidthMapping(
    table.column        = weight_col,
    table.column.values = weight_range,
    widths              = width_range,
    mapping.type        = "continuous",
    style.name          = style_name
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
    .apply_nt_edge_styling(style_name)
  }

  # Node color - passthrough on 'color' (every graph from the three-panel
  # pipeline carries this attribute unconditionally, via classify_hub_neighbors())
  RCy3::setNodeColorMapping(
    table.column = "color",
    table.column.values = NULL,  # Will use actual color values
    mapping.type = "passthrough",
    default.color = "#CCCCCC",
    style.name = style_name
  )

  # Node label - passthrough on 'name'
  RCy3::setNodeLabelMapping(
    table.column = "name",
    style.name = style_name
  )

  # Node position - passthrough mapping from x_coord/y_coord (added by the
  # three-panel layout pipeline) to Cytoscape's NODE_X_LOCATION/NODE_Y_LOCATION.
  # This is a generic, data-driven rule (read this node's own x_coord/y_coord),
  # not a literal shared value, so building it once here is safe - positions
  # still come out correct per network, since the rule reads from whichever
  # network's own node table the style ends up applied to.
  cat("    - Mapping node position to x_coord/y_coord (passthrough)\n")
  RCy3::updateStyleMapping(
    style.name = style_name,
    mapping = RCy3::mapVisualProperty(
      "NODE_X_LOCATION",
      "x_coord",
      "p"
    )
  )
  RCy3::updateStyleMapping(
    style.name = style_name,
    mapping = RCy3::mapVisualProperty(
      "NODE_Y_LOCATION",
      "y_coord",
      "p"
    )
  )

  invisible(style_name)
}
