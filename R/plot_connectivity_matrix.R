#' Plot a weighted connectivity matrix as a heatmap
#'
#' @param g An igraph object.
#' @param weight_attr Name of the edge weight attribute to plot. Default `"synapses"`.
#' @param row_groups Optional named list of node-name vectors, drawn as row group separators.
#' @param col_groups Optional named list of node-name vectors, drawn as column group separators.
#' @param order_rows Optional character vector giving row (presynaptic) node order.
#' @param order_cols Optional character vector giving column (postsynaptic) node order.
#' @param color_scale Vector of colors passed to [ggplot2::scale_fill_gradientn()].
#' @param show_values If `TRUE`, overlay numeric weight labels on each tile. Default `FALSE`.
#' @param max_weight Weight value at which the color scale saturates. Default `1000`.
#' @param title Plot title.
#'
#' @return A ggplot object.
#'
#' @examples
#' edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"), synapses = c(10, 5, 20))
#' g <- igraph::graph_from_data_frame(edges)
#' plot_connectivity_matrix(g, max_weight = 20)
#'
#' @export
plot_connectivity_matrix <- function(g,
                                      weight_attr = "synapses",
                                      row_groups = NULL,
                                      col_groups = NULL,
                                      order_rows = NULL,
                                      order_cols = NULL,
                                      color_scale = c("white", "blue", "darkblue", "red"),
                                      show_values = FALSE,
                                      max_weight = 1000,
                                      title = "Connectivity Matrix") {

  adj_matrix <- igraph::as_adjacency_matrix(g, attr = weight_attr, sparse = FALSE)
  all_nodes <- rownames(adj_matrix)

  if (!is.null(order_rows)) {
    order_rows_filtered <- order_rows[order_rows %in% all_nodes]
    missing_rows <- setdiff(order_rows, all_nodes)
    if (length(missing_rows) > 0) {
      cat("Warning:", length(missing_rows), "row nodes not in graph\n")
    }
  } else {
    order_rows_filtered <- all_nodes
  }

  if (!is.null(order_cols)) {
    order_cols_filtered <- order_cols[order_cols %in% all_nodes]
    missing_cols <- setdiff(order_cols, all_nodes)
    if (length(missing_cols) > 0) {
      cat("Warning:", length(missing_cols), "col nodes not in graph\n")
    }
  } else {
    order_cols_filtered <- all_nodes
  }

  adj_matrix <- adj_matrix[order_rows_filtered, order_cols_filtered, drop = FALSE]

  matrix_df <- as.data.frame(adj_matrix, stringsAsFactors = FALSE)
  matrix_df$from <- rownames(adj_matrix)

  matrix_df <- matrix_df %>%
    tidyr::pivot_longer(-from, names_to = "to", values_to = "weight")

  matrix_df$weight_capped <- pmin(matrix_df$weight, max_weight)

  if (!is.null(row_groups)) {
    row_group_list <- lapply(names(row_groups), function(name) {
      data.frame(node = row_groups[[name]], group = name, stringsAsFactors = FALSE)
    })
    row_group_df <- dplyr::bind_rows(row_group_list)
    matrix_df <- matrix_df %>% dplyr::left_join(row_group_df, by = c("from" = "node"))
  }

  if (!is.null(col_groups)) {
    col_group_list <- lapply(names(col_groups), function(name) {
      data.frame(node = col_groups[[name]], group = name, stringsAsFactors = FALSE)
    })
    col_group_df <- dplyr::bind_rows(col_group_list)
    matrix_df <- matrix_df %>% dplyr::left_join(col_group_df, by = c("to" = "node"))
  }

  matrix_df$from <- factor(matrix_df$from, levels = rev(order_rows_filtered))
  matrix_df$to <- factor(matrix_df$to, levels = order_cols_filtered)

  p <- ggplot2::ggplot(matrix_df, ggplot2::aes(x = to, y = from, fill = weight_capped)) +
    ggplot2::geom_tile(color = "grey90", linewidth = 0.5) +
    ggplot2::scale_fill_gradientn(
      colors = color_scale,
      limits = c(0, max_weight),
      breaks = c(0, max_weight / 2, max_weight),
      labels = c("0", as.character(max_weight / 2), paste0(">", max_weight)),
      na.value = "white",
      name = "Weight"
    ) +
    ggplot2::scale_x_discrete(position = "top", drop = FALSE) +
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 90, hjust = 0, vjust = 0.5, size = 8),
      axis.text.y = ggplot2::element_text(size = 8),
      axis.title = ggplot2::element_text(size = 10),
      panel.grid = ggplot2::element_blank(),
      legend.position = "right"
    ) +
    ggplot2::labs(x = "Postsynaptic neuron type",
                  y = "Presynaptic neuron type",
                  title = title)

  if (!is.null(col_groups)) {
    col_sizes <- sapply(col_groups, function(grp) sum(grp %in% order_cols_filtered))
    col_boundaries <- cumsum(col_sizes)
    if (length(col_boundaries) > 1) {
      for (i in 1:(length(col_boundaries) - 1)) {
        if (col_boundaries[i] > 0) {
          p <- p + ggplot2::geom_vline(xintercept = col_boundaries[i] + 0.5, color = "black", linewidth = 1)
        }
      }
    }
  }

  if (!is.null(row_groups)) {
    row_sizes <- sapply(row_groups, function(grp) sum(grp %in% order_rows_filtered))
    row_boundaries <- cumsum(row_sizes)
    if (length(row_boundaries) > 1) {
      for (i in 1:(length(row_boundaries) - 1)) {
        if (row_boundaries[i] > 0) {
          p <- p + ggplot2::geom_hline(yintercept = row_boundaries[i] + 0.5, color = "black", linewidth = 1)
        }
      }
    }
  }

  if (show_values) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = ifelse(weight > 0, round(weight), "")),
                                 size = 2, color = "black")
  }

  p
}
