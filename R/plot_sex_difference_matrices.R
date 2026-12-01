#' Plot male-vs-female percent-difference connectivity matrices, in three progressively filtered versions
#'
#' Computes percent-of-total-input matrices for male and female graphs, their
#' difference (male - female), and renders three heatmaps: all nodes, excluding
#' sex-specific nodes, and excluding sex-specific + dimorphic nodes. Edges
#' present in only one sex are marked with an "x".
#'
#' @param g_male Male igraph object.
#' @param g_female Female igraph object.
#' @param nodes Character vector of node names to include (version 1 / "all inputs").
#' @param dimorphism_LUT Dimorphism lookup table (see [update_dimorphism_LUT()]).
#' @param weight_attr Edge weight column name. Default `"synapses"`.
#' @param order_rows Optional character vector giving row order (defaults to each version's node list).
#' @param order_cols Optional character vector giving column order (defaults to each version's node list).
#' @param title_prefix Prefix used in each plot's title. Default `"Sex Difference"`.
#' @param color_limit Fixed symmetric color-scale limit for the difference values. If `NULL`
#'   (default), computed per-plot from the data.
#' @param sex_specific_categories `dimorphism_LUT` categories excluded from version 2 (and, combined
#'   with `dimorphic_categories`, from version 3). If `NULL` (the default), falls back to
#'   `c("Sex Specific", "Known Sex Specific", "Potentially Sex Specific")`.
#' @param dimorphic_categories `dimorphism_LUT` categories additionally excluded from version 3.
#'   If `NULL` (the default), falls back to `c("Dimorphic", "Known Dimorphic")`.
#'
#' @return Invisibly, a list: `all_inputs`/`exclude_sex_specific`/`exclude_sex_and_dimorphic`
#'   (difference matrices), `data` (the three underlying difference data frames), `plots`
#'   (the three ggplot objects), and `node_lists` (the node set used in each version).
#'
#' @examples
#' edges <- data.frame(from = c("A", "B"), to = c("B", "A"), synapses = c(10, 5))
#' g <- igraph::graph_from_data_frame(edges)
#' lut <- data.frame(cell_type = c("A", "B"), dimorphism = "Homologous")
#' plot_sex_difference_matrices(g, g, c("A", "B"), lut)
#'
#' @export
plot_sex_difference_matrices <- function(g_male, g_female, nodes, dimorphism_LUT,
                                          weight_attr = "synapses",
                                          order_rows = NULL, order_cols = NULL,
                                          title_prefix = "Sex Difference",
                                          color_limit = NULL,
                                          sex_specific_categories = NULL,
                                          dimorphic_categories = NULL) {

  if (is.null(sex_specific_categories)) {
    sex_specific_categories <- c("Sex Specific", "Known Sex Specific", "Potentially Sex Specific")
  }
  if (is.null(dimorphic_categories)) {
    dimorphic_categories <- c("Dimorphic", "Known Dimorphic")
  }

  # dimorphism_LUT <- update_dimorphism_LUT(dimorphism_LUT)  # Now performed once when loading data

  nodes_to_exclude_v2 <- dimorphism_LUT %>%
    dplyr::filter(dimorphism %in% sex_specific_categories) %>%
    dplyr::pull(cell_type)

  nodes_to_exclude_v3 <- dimorphism_LUT %>%
    dplyr::filter(dimorphism %in% c(sex_specific_categories, dimorphic_categories)) %>%
    dplyr::pull(cell_type)

  nodes_v1 <- nodes
  nodes_v2 <- setdiff(nodes, nodes_to_exclude_v2)
  nodes_v3 <- setdiff(nodes, nodes_to_exclude_v3)

  edges_male <- igraph::as_data_frame(g_male, what = "edges")
  edges_female <- igraph::as_data_frame(g_female, what = "edges")

  edges_male <- edges_male %>%
    dplyr::left_join(dimorphism_LUT %>% dplyr::select(cell_type, dimorphism),
                      by = c("from" = "cell_type")) %>%
    dplyr::rename(from_dimorphism = dimorphism)

  edges_female <- edges_female %>%
    dplyr::left_join(dimorphism_LUT %>% dplyr::select(cell_type, dimorphism),
                      by = c("from" = "cell_type")) %>%
    dplyr::rename(from_dimorphism = dimorphism)

  calc_percent_matrix <- function(edges, node_subset, exclude_categories = NULL) {
    edges_for_calc <- edges
    if (!is.null(exclude_categories)) {
      edges_for_calc <- edges_for_calc %>%
        dplyr::filter(is.na(from_dimorphism) | !from_dimorphism %in% exclude_categories)
    }

    total_input <- edges_for_calc %>%
      dplyr::group_by(to) %>%
      dplyr::summarise(total = sum(.data[[weight_attr]]), .groups = "drop")

    percent_edges <- edges_for_calc %>%
      dplyr::left_join(total_input, by = "to") %>%
      dplyr::mutate(percent = (.data[[weight_attr]] / total) * 100)

    percent_edges %>%
      dplyr::filter(from %in% node_subset & to %in% node_subset) %>%
      dplyr::select(from, to, percent)
  }

  calc_diff_data <- function(male_df, female_df, node_subset) {
    male_agg <- male_df %>%
      dplyr::group_by(from, to) %>%
      dplyr::summarise(percent = sum(percent), .groups = "drop")

    female_agg <- female_df %>%
      dplyr::group_by(from, to) %>%
      dplyr::summarise(percent = sum(percent), .groups = "drop")

    complete_grid <- expand.grid(from = node_subset, to = node_subset, stringsAsFactors = FALSE)

    complete_grid %>%
      dplyr::left_join(male_agg, by = c("from", "to")) %>%
      dplyr::rename(percent_male = percent) %>%
      dplyr::left_join(female_agg, by = c("from", "to")) %>%
      dplyr::rename(percent_female = percent) %>%
      dplyr::mutate(
        present_in_male = !is.na(percent_male),
        present_in_female = !is.na(percent_female),
        edge_status = dplyr::case_when(
          !present_in_male & !present_in_female ~ "absent_both",
          present_in_male & !present_in_female ~ "male_only",
          !present_in_male & present_in_female ~ "female_only",
          TRUE ~ "both"
        ),
        percent_male = tidyr::replace_na(percent_male, 0),
        percent_female = tidyr::replace_na(percent_female, 0),
        difference = percent_male - percent_female
      )
  }

  plot_diff_matrix <- function(diff_df, title, rows_order, cols_order, color_limit = NULL) {
    diff_df$from <- factor(diff_df$from, levels = rev(rows_order))
    diff_df$to <- factor(diff_df$to, levels = cols_order)

    edges_both <- diff_df %>% dplyr::filter(edge_status == "both")
    edges_male_only <- diff_df %>% dplyr::filter(edge_status == "male_only")
    edges_female_only <- diff_df %>% dplyr::filter(edge_status == "female_only")
    edges_absent <- diff_df %>% dplyr::filter(edge_status == "absent_both")

    if (is.null(color_limit)) {
      max_abs <- max(abs(edges_both$difference), na.rm = TRUE)
      if (is.infinite(max_abs) || is.na(max_abs)) max_abs <- 1
    } else {
      max_abs <- color_limit
    }

    ggplot2::ggplot(mapping = ggplot2::aes(x = to, y = from)) +
      ggplot2::geom_tile(data = edges_absent, fill = "grey95", color = "grey90", linewidth = 0.5) +
      ggplot2::geom_tile(data = edges_male_only, fill = "white", color = "grey90", linewidth = 0.5) +
      ggplot2::geom_tile(data = edges_female_only, fill = "white", color = "grey90", linewidth = 0.5) +
      ggplot2::geom_tile(data = edges_both, ggplot2::aes(fill = difference), color = "grey90", linewidth = 0.5) +
      ggplot2::geom_text(data = edges_male_only, label = "x", color = "blue", size = 4, fontface = "bold") +
      ggplot2::geom_text(data = edges_female_only, label = "x", color = "red", size = 4, fontface = "bold") +
      ggplot2::scale_fill_gradient2(
        low = "red", mid = "white", high = "blue", midpoint = 0,
        limits = c(-max_abs, max_abs),
        oob = scales::squish,
        name = "% Diff\n(M - F)"
      ) +
      ggplot2::scale_x_discrete(position = "top") +
      ggplot2::scale_y_discrete(position = "left") +
      ggplot2::coord_fixed(ratio = 1) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 90, hjust = 0, vjust = 0.5, size = 8),
        axis.text.y = ggplot2::element_text(size = 8),
        axis.title = ggplot2::element_text(size = 10),
        panel.grid = ggplot2::element_blank(),
        legend.position = "right"
      ) +
      ggplot2::labs(x = "Target (postsynaptic)",
                     y = "Source (presynaptic)",
                     title = title,
                     caption = "x blue = male-only, x red = female-only")
  }

  to_matrix <- function(diff_df, rows_order, cols_order) {
    diff_df %>%
      dplyr::select(from, to, difference) %>%
      tidyr::pivot_wider(names_from = to, values_from = difference) %>%
      dplyr::arrange(match(from, rows_order)) %>%
      dplyr::select(from, dplyr::all_of(cols_order)) %>%
      tibble::column_to_rownames("from") %>%
      as.matrix()
  }

  male_v1 <- calc_percent_matrix(edges_male, nodes_v1)
  female_v1 <- calc_percent_matrix(edges_female, nodes_v1)

  male_v2 <- calc_percent_matrix(edges_male, nodes_v2, exclude_categories = sex_specific_categories)
  female_v2 <- calc_percent_matrix(edges_female, nodes_v2, exclude_categories = sex_specific_categories)

  male_v3 <- calc_percent_matrix(edges_male, nodes_v3,
                                  exclude_categories = c(sex_specific_categories, dimorphic_categories))
  female_v3 <- calc_percent_matrix(edges_female, nodes_v3,
                                    exclude_categories = c(sex_specific_categories, dimorphic_categories))

  diff_v1 <- calc_diff_data(male_v1, female_v1, nodes_v1)
  diff_v2 <- calc_diff_data(male_v2, female_v2, nodes_v2)
  diff_v3 <- calc_diff_data(male_v3, female_v3, nodes_v3)

  if (!is.null(order_rows)) {
    order_rows_v1 <- order_rows[order_rows %in% nodes_v1]
    order_rows_v2 <- order_rows[order_rows %in% nodes_v2]
    order_rows_v3 <- order_rows[order_rows %in% nodes_v3]
  } else {
    order_rows_v1 <- nodes_v1
    order_rows_v2 <- nodes_v2
    order_rows_v3 <- nodes_v3
  }

  if (!is.null(order_cols)) {
    order_cols_v1 <- order_cols[order_cols %in% nodes_v1]
    order_cols_v2 <- order_cols[order_cols %in% nodes_v2]
    order_cols_v3 <- order_cols[order_cols %in% nodes_v3]
  } else {
    order_cols_v1 <- nodes_v1
    order_cols_v2 <- nodes_v2
    order_cols_v3 <- nodes_v3
  }

  p1 <- plot_diff_matrix(diff_v1, paste(title_prefix, "- All Inputs"), order_rows_v1, order_cols_v1, color_limit)
  p2 <- plot_diff_matrix(diff_v2, paste(title_prefix, "- Excluding Sex-Specific"), order_rows_v2, order_cols_v2, color_limit)
  p3 <- plot_diff_matrix(diff_v3, paste(title_prefix, "- Excluding Sex-Specific & Dimorphic"), order_rows_v3, order_cols_v3, color_limit)

  print(p1)
  print(p2)
  print(p3)

  invisible(list(
    all_inputs = to_matrix(diff_v1, order_rows_v1, order_cols_v1),
    exclude_sex_specific = to_matrix(diff_v2, order_rows_v2, order_cols_v2),
    exclude_sex_and_dimorphic = to_matrix(diff_v3, order_rows_v3, order_cols_v3),
    data = list(v1 = diff_v1, v2 = diff_v2, v3 = diff_v3),
    plots = list(p1 = p1, p2 = p2, p3 = p3),
    node_lists = list(v1 = nodes_v1, v2 = nodes_v2, v3 = nodes_v3)
  ))
}
