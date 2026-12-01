#' comparr: compare connectivity between two connectomes
#'
#' Tools for comparing cell-type connectivity between two connectomes, and
#' for turning those comparisons into network figures in Cytoscape.
#'
#' comparr is currently set up for comparisons across sexes in insects. It
#' requires one female and one male dataset. Settings for more general
#' comparisons between any two connectomes are under development.
#'
#' @section Main functions:
#' * Spoke graphs (one cell type, female vs male):
#'   [run_three_panel_comparison()], [export_directional_graphs_to_cytoscape()].
#' * Circuit graphs: [add_percent_columns()], [add_attributes()],
#'   [add_nt_attribute()], [subtract_graphs()], [apply_layout_table()].
#' * Left/right (lateralised) graphs: [lateralize_type_edges()],
#'   [lateralize_lut()], [layout_symmetric()].
#' * Cytoscape styles and hand-tuned layouts: [load_comparr_styles()],
#'   [mirror_cytoscape_layout()], [mirror_cytoscape_edge_bends()],
#'   [mirror_cytoscape_node_styles()], [copy_cytoscape_layout()].
#'
#' The mock dataset ([mock_type_edges_f] and friends) is used in the
#' examples. See the README for a worked walk-through.
#'
#' @keywords internal
"_PACKAGE"
