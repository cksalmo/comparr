#' Draw shared/unshared neighbor weight columns on the current plot
#'
#' Internal helper for [run_three_panel_comparison()]/
#' `plot_directional_analysis()`. Draws two columns of text in the right
#' margin of the currently open plot device, listing shared vs. unshared
#' neighbor nodes and their weight percentages for the left/right hub. Pure
#' plotting side effect - assumes the caller has already set wide right
#' margins via `par(mar = ...)`.
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param coi Cell type of interest (hub prefix).
#' @param graph_type `"outward"`, `"inward"`, or `"both"` - determines which
#'   direction is used to compute shared nodes.
#' @param edge_width_scale_factor Divisor used to convert edge weights back to percentages.
#'
#' @return `NULL`, invisibly; called for its plotting side effect.
#' @noRd
add_weight_columns <- function(g, coi, graph_type = "both", edge_width_scale_factor) {
  left_weights <- get_node_weights(g, coi, "left", edge_width_scale_factor)
  right_weights <- get_node_weights(g, coi, "right", edge_width_scale_factor)

  if (graph_type == "outward") {
    shared_nodes <- get_shared_nodes(g, coi, direction = "output")
  } else if (graph_type == "inward") {
    shared_nodes <- get_shared_nodes(g, coi, direction = "input")
  } else {
    shared_nodes <- get_shared_nodes(g, coi, direction = "both")
  }

  left_shared <- left_weights[left_weights$node %in% shared_nodes, ]
  left_unshared <- left_weights[!left_weights$node %in% shared_nodes, ]
  right_shared <- right_weights[right_weights$node %in% shared_nodes, ]
  right_unshared <- right_weights[!right_weights$node %in% shared_nodes, ]

  usr <- graphics::par("usr")

  plot_width <- usr[2] - usr[1]
  plot_height <- usr[4] - usr[3]

  col1_x <- usr[2] + plot_width * 0.02
  col2_x <- usr[2] + plot_width * 0.10

  graphics::par(xpd = TRUE)

  graphics::text(col1_x, usr[4] * 0.95, paste0(coi, "F"), font = 2, cex = 0.6, adj = 0)
  graphics::text(col2_x, usr[4] * 0.95, paste0(coi, "M"), font = 2, cex = 0.6, adj = 0)

  max_shared <- max(nrow(left_shared), nrow(right_shared))
  max_unshared <- max(nrow(left_unshared), nrow(right_unshared))

  line_height <- plot_height * 0.01
  section_gap <- plot_height * 0.015
  header_height <- plot_height * 0.01

  current_y <- usr[4] * 0.88

  if (max_shared > 0) {
    graphics::text(col1_x, current_y, "Shared:", font = 2, cex = 0.5, adj = 0)
    graphics::text(col2_x, current_y, "Shared:", font = 2, cex = 0.5, adj = 0)
    current_y <- current_y - header_height

    for (i in 1:max_shared) {
      y_pos <- current_y - (i - 1) * line_height

      if (i <= nrow(left_shared)) {
        display_node <- ifelse(nchar(left_shared$node[i]) > 20,
                                paste0(substr(left_shared$node[i], 1, 20), "..."),
                                left_shared$node[i])
        label <- sprintf("%s (%.2f%%)", display_node, left_shared$weight[i])
        graphics::text(col1_x, y_pos, label, cex = 0.45, adj = 0)
      }

      if (i <= nrow(right_shared)) {
        display_node <- ifelse(nchar(right_shared$node[i]) > 20,
                                paste0(substr(right_shared$node[i], 1, 20), "..."),
                                right_shared$node[i])
        label <- sprintf("%s (%.2f%%)", display_node, right_shared$weight[i])
        graphics::text(col2_x, y_pos, label, cex = 0.45, adj = 0)
      }
    }

    current_y <- current_y - max_shared * line_height - section_gap
  }

  if (max_unshared > 0) {
    graphics::text(col1_x, current_y, "Unshared:", font = 2, cex = 0.5, adj = 0)
    graphics::text(col2_x, current_y, "Unshared:", font = 2, cex = 0.5, adj = 0)
    current_y <- current_y - header_height

    for (i in 1:max_unshared) {
      y_pos <- current_y - (i - 1) * line_height

      if (i <= nrow(left_unshared)) {
        display_node <- ifelse(nchar(left_unshared$node[i]) > 20,
                                paste0(substr(left_unshared$node[i], 1, 20), "..."),
                                left_unshared$node[i])
        label <- sprintf("%s (%.2f%%)", display_node, left_unshared$weight[i])
        graphics::text(col1_x, y_pos, label, cex = 0.45, adj = 0)
      }

      if (i <= nrow(right_unshared)) {
        display_node <- ifelse(nchar(right_unshared$node[i]) > 20,
                                paste0(substr(right_unshared$node[i], 1, 20), "..."),
                                right_unshared$node[i])
        label <- sprintf("%s (%.2f%%)", display_node, right_unshared$weight[i])
        graphics::text(col2_x, y_pos, label, cex = 0.45, adj = 0)
      }
    }
  }

  graphics::par(xpd = FALSE)
}
