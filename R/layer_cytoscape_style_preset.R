#' Layer a size/shape/font preset on top of an already-built Cytoscape style
#'
#' TEST FUNCTION: a lighter counterpart to [build_shared_cytoscape_style()],
#' matching the actual scope of [apply_sc_comparison_style()]'s style-building
#' work. Copies `base_style` (assumed to already have node color, node label,
#' and node position rules fully set - e.g. by [build_shared_cytoscape_style()])
#' and only overrides node font size, node shape, node size (by
#' `super_class`), edge width mapping, and (if `arrow_mode = "by_nt"`)
#' edge/arrow color and arrow shape. The by-nt edge styling is re-applied
#' explicitly here rather than relied upon via `RCy3::copyVisualStyle()`
#' inheritance, since that doesn't reliably carry it over into the copy.
#' Node color/label/position are skipped, since those genuinely are carried
#' over correctly by the copy.
#'
#' @param style_name Name for the new style.
#' @param base_style Already-built style to copy from and layer on top of.
#' @param class_sizes Named numeric vector of node sizes by `super_class`.
#' @param default_size Size for any `super_class` value not listed in
#'   `class_sizes` (including blank/untyped `""`).
#' @param node_shape Node shape (default `"ELLIPSE"`).
#' @param node_width Optional explicit node width (used with `node_height` instead of `class_sizes`).
#' @param node_height Optional explicit node height (used with `node_width` instead of `class_sizes`).
#' @param font_size Node label font size.
#' @param weight_col Edge attribute to use for width scaling.
#' @param width_range `c(min_width, max_width)` for edge width mapping.
#' @param weight_range `c(min_weight, max_weight)` for edge width mapping's data domain.
#' @param arrow_mode Arrow shape mode: `"arrow"`, `"circle"`, or `"by_nt"`. Only
#'   `"by_nt"` actually re-applies anything here - `"arrow"`/`"circle"` are
#'   assumed already set correctly on `base_style` (and reliably inherited by
#'   the copy).
#' @param has_nt Whether neurotransmitter attributes are present (only
#'   relevant when `arrow_mode = "by_nt"`).
#'
#' @return The style name, invisibly.
#'
#' @examples
#' \dontrun{
#' layer_cytoscape_style_preset("large_circles", base_style = "default_single_cell_type",
#'                              class_sizes = c("MN" = 400, "DN" = 400), hub_size = 500)
#' }
#'
#' @export
layer_cytoscape_style_preset <- function(style_name,
                                          base_style,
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
                                          weight_range = c(0, 100),
                                          arrow_mode = "arrow",
                                          has_nt = FALSE) {

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  cat("  - Layering style: ", style_name, " (from '", base_style, "') ...\n", sep = "")

  # Copy from the already-built base style - inherits node color, node
  # label, and node position rules unchanged
  RCy3::copyVisualStyle(base_style, style_name)

  # Remove any font size mapping inherited from base_style, then set a flat default
  tryCatch({
    RCy3::deleteStyleMapping(style.name = style_name, visual.prop = "NODE_LABEL_FONT_SIZE")
  }, error = function(e) NULL)  # silently ignore if no mapping exists
  RCy3::setNodeFontSizeDefault(font_size, style.name = style_name)

  # Node shape
  RCy3::setNodeShapeDefault(node_shape, style.name = style_name)

  # Node size by super_class. default_size covers any super_class value not
  # listed in class_sizes, including blank/untyped "" nodes - c(..., "" = x)
  # isn't valid R syntax (a zero-length argument name errors), so this is
  # how those get sized instead of a vector entry.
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

  # Edge width
  RCy3::setEdgeLineWidthMapping(
    table.column        = weight_col,
    table.column.values = weight_range,
    widths              = width_range,
    mapping.type        = "continuous",
    style.name          = style_name
  )

  # Edge/arrow color and arrow shape by neurotransmitter - re-applied
  # explicitly (not relied upon via copyVisualStyle() inheritance)
  if (arrow_mode == "by_nt" && has_nt) {
    .apply_nt_edge_styling(style_name)
  }

  invisible(style_name)
}
