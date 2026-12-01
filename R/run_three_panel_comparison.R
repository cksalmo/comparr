#' Compare a cell type's connectivity across two datasets as a three-panel plot
#'
#' The primary entry point of the three-panel comparison pipeline. For a given
#' cell type `coi`, builds a combined graph from two edge tables (each tagged
#' with a sex/dataset suffix, `"<coi>F"` and `"<coi>M"`), then renders three
#' panels: edges going out from the two hub nodes, edges coming in to them,
#' and reciprocal (bidirectional) connections between them - each colored by
#' connectivity role and dimorphism classification.
#'
#' @param coi Cell type of interest, e.g. `"IN11A001"`.
#' @param female_type_edges Female dataset's cell-type edge table (columns `from`, `to`,
#'   `synapses`). Its copy of the hub is named `"<coi>F"`, and its edges have
#'   `group = "female"`.
#' @param male_type_edges Male dataset's cell-type edge table (columns `from`, `to`,
#'   `synapses`). Its copy of the hub is named `"<coi>M"`, and its edges have
#'   `group = "male"`.
#' @param dimorphism_LUT Dimorphism lookup table (see [update_dimorphism_LUT()]).
#' @param plot_threshold_pct Minimum percent-of-input/output required to keep an edge in the
#'   plots. Default `0.05`.
#' @param edge_width_scale_factor Scale factor applied to edge weights for plot line
#'   thickness (undone before returning). Default `10`.
#' @param save_pdf Whether to also save the three-panel plot as a PDF. Default `TRUE`.
#' @param check_plot_in_r Whether to draw the three-panel plot to the current graphics
#'   device. Default `TRUE`. If the plot window is too small to draw in (base R's
#'   "figure margins too large"), the plot is skipped with a warning and the rest of the
#'   function still runs; enlarge the window or use `save_pdf = TRUE` to see it.
#' @param output_dir Directory the PDF is saved to, if `save_pdf = TRUE`. Default `"."`.
#' @param hold_out Optional character vector of cell types to exclude from the resulting
#'   graph/layout/plots. Applied after `percent_input`/`percent_output` are computed from
#'   the untouched `female_type_edges`/`male_type_edges`, so held-out types'
#'   synapses are still correctly counted toward those percentages for every other node -
#'   only the held-out nodes/edges themselves are dropped from the graph. Default `NULL`
#'   (nothing held out).
#' @param nt_consensus Optional NT table (columns `cell_type`, `consensus_neurotransmitter`).
#'   If given, edges get an `nt` attribute from their presynaptic cell type (via
#'   [add_nt_attribute()], plus a separate lookup for the hub nodes) and a
#'   `color_r_edges` attribute that colours them by NT in the R plots, with a matching
#'   legend: GABA/glutamate black, acetylcholine green, monoamines dark grey, unknown
#'   light grey. Default `NULL`: no NT attributes, and edges are plain grey.
#' @param nt_consensus_female,nt_consensus_male Optional per-hub NT tables for the
#'   `"<coi>F"`/`"<coi>M"` hubs, if the two datasets have their own; each falls back to
#'   `nt_consensus`. Default `NULL`.
#'
#' @return Invisibly, a list: `graph` (the full combined igraph object), `layout` (its layout
#'   matrix), `directional_graphs` (list of `outward`/`inward`/`reciprocal` subgraphs, each with
#'   layout coordinates attached), `edge_list` (the combined edge table used to build `graph`),
#'   and `loop_angles`. With `nt_consensus`, the graphs also carry edge `nt` and
#'   `color_r_edges` attributes, which are kept on Cytoscape export as edge table columns.
#'
#' @examples
#' edges <- data.frame(from = c("hubA", "n1"), to = c("n1", "hubA"), synapses = c(10, 5))
#' lut <- data.frame(cell_type = character(0), dimorphism = character(0))
#' run_three_panel_comparison("hub", edges, edges, lut, check_plot_in_r = FALSE, save_pdf = FALSE)
#'
#' @export
run_three_panel_comparison <- function(
    coi,
    female_type_edges,
    male_type_edges,
    dimorphism_LUT,
    plot_threshold_pct = 0.05,
    edge_width_scale_factor = 10,
    save_pdf = TRUE,
    check_plot_in_r = TRUE,
    output_dir = ".",
    hold_out = NULL,
    nt_consensus = NULL,
    nt_consensus_female = NULL,
    nt_consensus_male = NULL
) {

  message("Running three-panel comparison for: ", coi)

  # Hub dimorphism: the hubs are renamed "<coi>F"/"<coi>M" below, names the
  # dimorphism table doesn't contain, so add_attributes() would label them
  # "Homologous" whatever the coi really is. Look up the coi itself instead
  # (via add_attributes(), so the same rules apply as for every other node);
  # it's put on the hubs before anything else gives them a dimorphism, and
  # add_attributes() never overwrites an existing one.
  # dimorphism_LUT <- update_dimorphism_LUT(dimorphism_LUT)  # Now performed once when loading data
  hub_dimorphism <- add_attributes(data.frame(cell_type = coi), dimorphism_LUT)$dimorphism
  if (hub_dimorphism == "Sex Specific") {
    stop("Sex Specific hub node detected. Comparative spoke graphs are not appropriate for ",
         "sex specific hubs since there is no comparison to make. Consider using a different ",
         "network plot.", call. = FALSE)
  }

  # STEP 1: prepare edge lists ------------------------------------------------

  # group: which dataset each edge comes from (an edge attribute only)
  female_cellType <- female_type_edges %>%
    dplyr::mutate(group = "female")

  male_cellType <- male_type_edges %>%
    dplyr::mutate(group = "male")

  # Missing and blank ("") cell types both mean "no type": label them alike,
  # so blank-typed neurons don't become a node with an empty name (and
  # label), and hold_out = "untyped" catches both.
  female_cellType[is.na(female_cellType) | female_cellType == ""] <- "untyped"
  male_cellType[is.na(male_cellType) | male_cellType == ""] <- "untyped"

  female_cellType[female_cellType == coi] <- paste0(coi, "F")
  male_cellType[male_cellType == coi] <- paste0(coi, "M")

  female_cellType <- add_percent_columns(female_cellType, female_cellType,
                                        target_weight_col = "synapses",
                                        full_edge_weight_col = "synapses",
                                        from_col = "from",
                                        to_col = "to")

  male_cellType <- add_percent_columns(male_cellType, male_cellType,
                                        target_weight_col = "synapses",
                                        full_edge_weight_col = "synapses",
                                        from_col = "from",
                                        to_col = "to")

  female_cellType <- female_cellType %>%
    dplyr::filter(from == paste0(coi, "F") | to == paste0(coi, "F"))

  male_cellType <- male_cellType %>%
    dplyr::filter(from == paste0(coi, "M") | to == paste0(coi, "M"))

  comparison_edgeList <- rbind(female_cellType, male_cellType)

  # hold_out is applied AFTER percent_input/percent_output were computed
  # above from the untouched female_type_edges/male_type_edges -
  # so held-out types' contributed synapses are still correctly counted in
  # those percentages for every other node. Only the nodes/edges themselves
  # are excluded from here on: the graph, layout, classification, and plots
  # below are all built from comparison_edgeList as it stands at this point.
  if (!is.null(hold_out)) {
    comparison_edgeList <- comparison_edgeList %>%
      dplyr::filter(!(from %in% hold_out) & !(to %in% hold_out))
  }

  # NOTE: this selects (from, to, group, synapses, percent_input) and then
  # relabels the columns as (to, from, group, synapses, weight) - i.e. the
  # first two column *names* are swapped, but not their order/values. Since
  # graph_from_data_frame() below reads the first two columns positionally,
  # actual edge directionality is unaffected by this relabeling - only the
  # column names differ from what you might expect. Preserved as-is from the
  # original implementation.
  comparison_edgeList <- comparison_edgeList %>%
    dplyr::select(from, to, group, synapses, percent_input)

  colnames(comparison_edgeList) <- c("to", "from", "group", "synapses", "weight")

  # STEP 2: create graph -------------------------------------------------------

  g <- igraph::graph_from_data_frame(comparison_edgeList, directed = TRUE)

  # STEP 3: prepare for plotting ------------------------------------------------

  g_strong <- g

  # Optional NT: stored as edge attributes so the R plots can colour edges by
  # it (color_r_edges); colours are plain hex, transparency is added at plot time.
  if (!is.null(nt_consensus)) {
    g_strong <- add_nt_attribute(g_strong, nt_consensus)
  }
  if (!is.null(nt_consensus) || !is.null(nt_consensus_female) || !is.null(nt_consensus_male)) {
    g_strong <- .add_hub_nt(g_strong, coi, nt_consensus, nt_consensus_female, nt_consensus_male)
    igraph::E(g_strong)$color_r_edges <- .color_r_edges(igraph::E(g_strong)$nt)
  }
  igraph::E(g_strong)$weight <- igraph::E(g_strong)$weight * edge_width_scale_factor

  l <- custom_layout_semi_circle(g, coi = coi)

  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")

  # Hubs get the coi's own dimorphism (looked up at the top); other nodes keep
  # whatever they have, or none, for classify_hub_neighbors() to fill in.
  node_dimorphism <- igraph::vertex_attr(g_strong, "dimorphism")
  if (is.null(node_dimorphism)) node_dimorphism <- rep(NA_character_, igraph::vcount(g_strong))
  node_dimorphism[igraph::V(g_strong)$name %in% c(left_hub, right_hub)] <- hub_dimorphism
  igraph::V(g_strong)$dimorphism <- node_dimorphism
  g_strong <- classify_hub_neighbors(g_strong, left_hub, right_hub, coi, dimorphism_LUT)

  loop_angles <- set_loop_angles(g_strong, coi)

  # STEP 4: plot to screen ------------------------------------------------------

  directional_graphs <- plot_directional_analysis(
    g_strong, l, coi, loop_angles,
    dimorphism_LUT = dimorphism_LUT,
    threshold_pct = plot_threshold_pct,
    edge_width_scale_factor = edge_width_scale_factor,
    check_plot_in_r = check_plot_in_r
  )

  # STEP 5: save PDF (optional) -------------------------------------------------

  if (save_pdf) {
    x_range <- diff(range(l[, 1]))
    y_range <- diff(range(l[, 2]))
    natural_ratio <- x_range / y_range

    pdf_filename <- file.path(
      output_dir,
      sprintf("%s_single_cell_comparative_graphs_%.0fpct.pdf", coi, plot_threshold_pct)
    )

    if (natural_ratio > 1) {
      grDevices::pdf(pdf_filename, width = 10 * 3.5, height = 10 / natural_ratio + 1)
    } else {
      grDevices::pdf(pdf_filename, width = (10 * natural_ratio) * 3.5, height = 10)
    }

    # A fresh device (the PDF) needs its own plot() calls - the screen draw
    # above (if any) can't be reused for a different graphics device, so this
    # necessarily redraws (and recomputes the filtered subgraphs/layouts).
    directional_graphs <- plot_directional_analysis(
      g_strong, l, coi, loop_angles,
      dimorphism_LUT = dimorphism_LUT,
      threshold_pct = plot_threshold_pct,
      edge_width_scale_factor = edge_width_scale_factor,
      check_plot_in_r = TRUE
    )

    grDevices::dev.off()

    message("PDF saved to: ", pdf_filename)
  }

  # STEP 6: return results -------------------------------------------------------

  igraph::E(g_strong)$weight <- igraph::E(g_strong)$weight / edge_width_scale_factor

  igraph::E(directional_graphs$outward)$weight    <- igraph::E(directional_graphs$outward)$weight    / edge_width_scale_factor
  igraph::E(directional_graphs$inward)$weight     <- igraph::E(directional_graphs$inward)$weight     / edge_width_scale_factor
  igraph::E(directional_graphs$reciprocal)$weight <- igraph::E(directional_graphs$reciprocal)$weight / edge_width_scale_factor

  return(invisible(list(
    graph = g_strong,
    layout = l,
    directional_graphs = directional_graphs,
    edge_list = comparison_edgeList,
    loop_angles = loop_angles
  )))
}
