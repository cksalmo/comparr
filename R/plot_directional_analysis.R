#' Build, style, and (optionally) plot the three directional subgraphs
#'
#' Internal orchestrator for [run_three_panel_comparison()]. Builds the
#' outward/inward/reciprocal subgraphs, filters/colors/lays each out, and
#' (if `check_plot_in_r`) draws all three as a 3-panel base-R plot with
#' weight-column annotations and a legend, plus an edge NT legend if edges
#' carry `color_r_edges`. If the device is too small to draw in, the plot is
#' skipped with a warning instead of an error. Returns the three subgraphs
#' (with layout coordinates attached) for further use/export.
#'
#' @param g_strong An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param l Unused; retained for interface symmetry with the caller. See
#'   `custom_layout_semi_circle()`, which recomputes layouts internally per subgraph.
#' @param coi Cell type of interest (hub prefix).
#' @param loop_angles Unused; per-subgraph loop angles are recomputed
#'   internally via `set_loop_angles()`.
#' @param dimorphism_LUT A data frame with columns `cell_type` and `dimorphism`.
#' @param threshold_pct Minimum percent an edge must meet to be kept when plotting.
#' @param edge_width_scale_factor Divisor used to convert edge weights back to percentages.
#' @param check_plot_in_r If `TRUE`, draw the 3-panel base-R plot as a side effect.
#'
#' @return A list with `outward`, `inward`, `reciprocal` (igraph subgraphs)
#'   and `layout_outward`, `layout_inward`, `layout_reciprocal` (layout matrices).
#' @noRd
plot_directional_analysis <- function(g_strong, l, coi, loop_angles,
                                       dimorphism_LUT,
                                       threshold_pct,
                                       edge_width_scale_factor,
                                       check_plot_in_r = TRUE) {

  # Edges are drawn in whatever colour the graph carries in E(g)$color_r_edges
  # (set upstream, e.g. by NT in run_three_panel_comparison()); graphs with no
  # edge colours fall back to grey.
  edge_plot_colors <- function(g, alpha, fallback = "darkgrey") {
    cols <- igraph::E(g)$color_r_edges
    if (is.null(cols)) cols <- rep(fallback, igraph::ecount(g))
    grDevices::adjustcolor(cols, alpha.f = alpha)
  }

  # Edge NT legend, only when edges are coloured by NT. Checked on the full
  # graph so a panel with no edges still gets the legend.
  has_nt_colors <- "color_r_edges" %in% igraph::edge_attr_names(g_strong)
  draw_nt_legend <- function(alpha) {
    if (!has_nt_colors) return(invisible(NULL))
    palette <- .nt_edge_palette_r()
    graphics::legend(x = "bottom", legend = palette$label,
                      col = grDevices::adjustcolor(palette$color, alpha.f = alpha),
                      lwd = 3, bty = "n", cex = 0.8, horiz = TRUE, title = "Edge NT")
  }

  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")

  g_outward <- create_outward_only_graph(g_strong, coi)
  g_inward <- create_inward_only_graph(g_strong, coi)
  g_reciprocal <- create_reciprocal_graph(g_strong, coi)

  g_outward <- filter_edges_for_plot(g_outward, coi, threshold_pct, "outward", edge_width_scale_factor = edge_width_scale_factor)
  g_inward <- filter_edges_for_plot(g_inward, coi, threshold_pct, "inward", edge_width_scale_factor = edge_width_scale_factor)
  g_reciprocal <- filter_edges_for_plot(g_reciprocal, coi, threshold_pct, "both", edge_width_scale_factor = edge_width_scale_factor)

  # Why keep_hubs_only() is needed:
  # A panel can end up with no edges, either because the coi has no partners
  # of that kind (e.g. no reciprocal partners at all) or because none pass
  # `threshold_pct`. When that happens, create_*_graph() and
  # filter_edges_for_plot() delete the panel's edges but keep all its nodes.
  # Those partners are then connected to neither hub, so:
  #   * custom_layout_semi_circle() can't place them: it warns
  #     "Unplaced nodes: ..." and stacks them all at (0, 0);
  #   * they're drawn in the R plot and exported to Cytoscape as loose nodes
  #     with no edges.
  # Reducing an edgeless panel to just its hub(s) avoids both. Panels with
  # edges are unchanged (filtering already drops nodes that lose all their
  # edges).
  keep_hubs_only <- function(g) {
    if (igraph::ecount(g) > 0) return(g)
    igraph::delete_vertices(g, setdiff(igraph::V(g)$name, c(left_hub, right_hub)))
  }
  g_outward <- keep_hubs_only(g_outward)
  g_inward <- keep_hubs_only(g_inward)
  g_reciprocal <- keep_hubs_only(g_reciprocal)

  g_outward <- classify_hub_neighbors(g_outward, left_hub, right_hub, coi, dimorphism_LUT)
  g_inward <- classify_hub_neighbors(g_inward, left_hub, right_hub, coi, dimorphism_LUT)
  g_reciprocal <- classify_hub_neighbors(g_reciprocal, left_hub, right_hub, coi, dimorphism_LUT)

  # Final layouts computed here (not reused from the caller) because they're
  # based on the subsetted outward/inward/reciprocal graphs, not the full graph.
  l_outward <- custom_layout_semi_circle(g_outward, coi = coi, spacing = 1, center_x = 0,
                                          offset_x = 3, radius = 6, fan_angle = pi)
  l_inward <- custom_layout_semi_circle(g_inward, coi = coi, spacing = 1, center_x = 0,
                                         offset_x = 3, radius = 6, fan_angle = pi)
  l_reciprocal <- custom_layout_semi_circle(g_reciprocal, coi = coi, spacing = 1, center_x = 0,
                                             offset_x = 3, radius = 6, fan_angle = pi)

  loop_angles_outward <- set_loop_angles(g_outward, coi)
  loop_angles_inward <- set_loop_angles(g_inward, coi)
  loop_angles_reciprocal <- set_loop_angles(g_reciprocal, coi)

  legend_labels <- c("Female Specific", "Male Specific",
                      "Dimorphic", "Homologous", "Pot. Sex Specific", "Pot. Dimorphic")
  # These colors must match the actual vertex colors classify_hub_neighbors()
  # assigns. Hubs carry the coi's own dimorphism (set in
  # run_three_panel_comparison()) and are coloured by it like any other node,
  # so they need no legend entry of their own; they stand out by size and
  # their F/M label. Shared nodes are also not distinguished from other nodes
  # of the same dimorphism, so there's no separate "Shared I/O" entry.
  legend_fill <- c("#ff4400", "#4444ff",
                    "#ff44ff", "grey90", "darkorange", "grey60")

  if (check_plot_in_r) {

    # Only touch the graphics device when actually plotting, and restore the
    # caller's settings afterwards.
    old_par <- graphics::par(mfrow = c(1, 3), mar = c(2, 2, 3, 13))
    on.exit(graphics::par(old_par), add = TRUE)

    # A plot window too small for these margins makes base R stop with
    # "figure margins too large"; skip the drawing with a warning instead so
    # the rest of the analysis (and the returned graphs) still goes through.
    tryCatch({
      graphics::plot(g_outward, layout = l_outward,
                      main = paste("Outputs\n(", igraph::ecount(g_outward), ")"),
                      vertex.size = ifelse(igraph::V(g_outward)$name %in% c(paste0(coi, "F"), paste0(coi, "M")), 14, 6),
                      edge.width = igraph::E(g_outward)$weight / 30,
                      vertex.label = igraph::V(g_outward)$name,
                      vertex.label.cex = 0.6,
                      vertex.label.color = "black",
                      vertex.frame.color = NA,
                      edge.arrow.size = 0.3,
                      edge.arrow.width = 1,
                      edge.color = edge_plot_colors(g_outward, 0.4),
                      edge.loop.angle = loop_angles_outward,
                      asp = 0)
      add_weight_columns(g_outward, coi, "outward", edge_width_scale_factor = edge_width_scale_factor)
      graphics::legend(x = "top", inset = c(-1, 0),
                        legend = legend_labels, fill = legend_fill,
                        border = NA, bty = "n", cex = 1, pt.cex = 4,
                        x.intersp = 0.2, horiz = TRUE)
      draw_nt_legend(0.4)

      graphics::plot(g_inward, layout = l_inward,
                      main = paste("Inputs\n(", igraph::ecount(g_inward), ")"),
                      vertex.size = ifelse(igraph::V(g_inward)$name %in% c(paste0(coi, "F"), paste0(coi, "M")), 14, 6),
                      edge.width = igraph::E(g_inward)$weight / 30,
                      vertex.label = igraph::V(g_inward)$name,
                      vertex.label.cex = 0.6,
                      vertex.label.color = "black",
                      vertex.frame.color = NA,
                      edge.arrow.size = 0.3,
                      edge.arrow.width = 1,
                      edge.color = edge_plot_colors(g_inward, 0.4),
                      edge.loop.angle = loop_angles_inward,
                      asp = 0)
      add_weight_columns(g_inward, coi, "inward", edge_width_scale_factor = edge_width_scale_factor)
      graphics::legend(x = "top", inset = c(-1, 0),
                        legend = legend_labels, fill = legend_fill,
                        border = NA, bty = "n", cex = 1, pt.cex = 4,
                        x.intersp = 0.2, horiz = TRUE)
      draw_nt_legend(0.4)

      reciprocal_labels <- rep("", igraph::vcount(g_reciprocal))
      if (igraph::ecount(g_reciprocal) > 0) {
        edge_list_reciprocal <- igraph::as_edgelist(g_reciprocal)
        nodes_with_reciprocal <- unique(c(edge_list_reciprocal[, 1], edge_list_reciprocal[, 2]))

        for (node in nodes_with_reciprocal) {
          node_index <- which(igraph::V(g_reciprocal)$name == node)
          if (length(node_index) > 0) {
            reciprocal_labels[node_index] <- node
          }
        }
      }

      graphics::plot(g_reciprocal, layout = l_reciprocal,
                      main = paste("Reciprocal Connections\n(", igraph::ecount(g_reciprocal), ")"),
                      vertex.size = ifelse(igraph::V(g_reciprocal)$name %in% c(paste0(coi, "F"), paste0(coi, "M")), 14, 6),
                      edge.width = igraph::E(g_reciprocal)$weight / 30,
                      vertex.label = reciprocal_labels,
                      vertex.label.cex = 0.6,
                      vertex.label.color = "black",
                      vertex.frame.color = NA,
                      edge.color = edge_plot_colors(g_reciprocal, 0.3),
                      edge.arrow.size = 0.25,
                      edge.arrow.width = 1,
                      edge.loop.angle = loop_angles_reciprocal,
                      edge.curved = 0.2,
                      asp = 0)
      add_weight_columns(g_reciprocal, coi, "both", edge_width_scale_factor = edge_width_scale_factor)
      graphics::legend(x = "top", inset = c(-1, 0),
                        legend = legend_labels, fill = legend_fill,
                        border = NA, bty = "n", cex = 1, pt.cex = 4,
                        x.intersp = 0.2, horiz = TRUE)
      draw_nt_legend(0.3)
    }, error = function(e) {
      if (!grepl("figure margins too large|plot region too large", conditionMessage(e))) stop(e)
      warning("Plot window too small to draw the three-panel plot for ", coi,
              "; skipped it. Enlarge the plot window, or use save_pdf = TRUE.",
              call. = FALSE)
    })
  }

  g_outward <- add_layout_attributes(g_outward, l_outward)
  g_inward <- add_layout_attributes(g_inward, l_inward)
  g_reciprocal <- add_layout_attributes(g_reciprocal, l_reciprocal)

  list(outward = g_outward,
       inward = g_inward,
       reciprocal = g_reciprocal,
       layout_outward = l_outward,
       layout_inward = l_inward,
       layout_reciprocal = l_reciprocal)
}
