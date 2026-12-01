#' Build sex-separated connectivity matrices and subgraphs for a node set
#'
#' @param node_set Character vector of cell types to include.
#' @param female_edges Female dataset's edge table, with columns `from`, `to`, and `weight_attr`.
#' @param male_edges Male dataset's edge table, with columns `from`, `to`, and `weight_attr`.
#' @param dimorphism_LUT Dimorphism lookup table (see [update_dimorphism_LUT()]).
#' @param nt_consensus_female Optional neurotransmitter consensus table for the female dataset.
#' @param nt_consensus_male Optional neurotransmitter consensus table for the male dataset.
#' @param weight_attr Edge weight column name. Default `"synapses"`.
#' @param percent_threshold Minimum percent input or output required to retain an edge. Default `0.5`.
#' @param sex_specific_categories `dimorphism_LUT` categories to treat as sex-specific and
#'   exclude from the "shared" (sex-specific-excluded) matrices/graphs.
#' @param plot_matrices Whether to call [plot_connectivity_matrix()] for each matrix. Default `TRUE`.
#' @param color_scale Color scale passed to [plot_connectivity_matrix()].
#' @param row_groups Optional named list of row groups for [plot_connectivity_matrix()].
#' @param col_groups Optional named list of col groups for [plot_connectivity_matrix()].
#'
#' @return Invisibly, a named list: `g_female`/`g_male` (full igraph objects),
#'   `g_female_shared`/`g_male_shared` (sex-specific-excluded igraph objects),
#'   `adj_female`/`adj_male`/`adj_female_shared`/`adj_male_shared` (adjacency
#'   matrices), `female_edges_filtered`/`male_edges_filtered`/`female_shared_filtered`/`male_shared_filtered`,
#'   `node_set`, `shared_nodes`, and `sex_specific_excluded`.
#'
#' @examples
#' edges <- data.frame(from = c("A", "B"), to = c("B", "A"), synapses = c(10, 5))
#' lut <- data.frame(cell_type = c("A", "B"), dimorphism = "Homologous")
#' build_sex_comparison(c("A", "B"), edges, edges, lut, plot_matrices = FALSE)
#'
#' @export
build_sex_comparison <- function(
    node_set,
    female_edges,
    male_edges,
    dimorphism_LUT,
    nt_consensus_female = NULL,
    nt_consensus_male   = NULL,
    weight_attr         = "synapses",
    percent_threshold   = 0.5,
    sex_specific_categories = c("Sex Specific", "Known Sex Specific",
                                 "Potentially Sex Specific"),
    plot_matrices       = TRUE,
    color_scale         = c("white", "orange", "red"),
    row_groups          = NULL,
    col_groups          = NULL
) {

  message("Building sex-separated circuit (", length(node_set), " nodes)")

  .filter_edges <- function(edges, nodes, full_edges) {
    sub <- edges[edges$from %in% nodes & edges$to %in% nodes, ]
    sub <- add_percent_columns(sub, full_edges,
                                target_weight_col    = weight_attr,
                                full_edge_weight_col = weight_attr,
                                from_col = "from",
                                to_col   = "to")
    sub[sub$percent_input >= percent_threshold |
          sub$percent_output >= percent_threshold, ]
  }

  .make_graph <- function(edges, nodes, dimorphism_LUT, nt_LUT = NULL) {
    g <- igraph::graph_from_data_frame(edges, directed = TRUE)
    g <- add_attributes(g, dimorphism_LUT)
    if (!is.null(nt_LUT)) g <- add_nt_attribute(g, nt_LUT = nt_LUT)

    missing <- nodes[!nodes %in% igraph::V(g)$name]
    if (length(missing) > 0)
      g <- igraph::add_vertices(g, length(missing), name = missing)

    igraph::permute(g, match(igraph::V(g)$name, nodes))
  }

  .make_adj_matrix <- function(edges, nodes, weight_attr) {
    mat <- matrix(0, nrow = length(nodes), ncol = length(nodes),
                  dimnames = list(nodes, nodes))
    for (i in seq_len(nrow(edges))) {
      f <- edges$from[i]
      t <- edges$to[i]
      if (f %in% nodes && t %in% nodes) {
        mat[f, t] <- mat[f, t] + edges[[weight_attr]][i]
      }
    }
    mat
  }

  # 1. Filter edge tables to node_set
  female_sub <- .filter_edges(female_edges, node_set, female_edges)
  male_sub <- .filter_edges(male_edges, node_set, male_edges)
  message("Edges retained - female: ", nrow(female_sub), ", male: ", nrow(male_sub))

  # 2. Full subgraphs (male and female)
  g_female <- .make_graph(female_sub, node_set, dimorphism_LUT, nt_consensus_female)
  g_male   <- .make_graph(male_sub, node_set, dimorphism_LUT, nt_consensus_male)
  message("Female graph: ", igraph::vcount(g_female), " nodes, ", igraph::ecount(g_female), " edges")
  message("Male graph: ", igraph::vcount(g_male), " nodes, ", igraph::ecount(g_male), " edges")

  # 3. Sex-specific-excluded subgraphs
  sex_specific_nodes <- dimorphism_LUT$cell_type[
    dimorphism_LUT$dimorphism %in% sex_specific_categories
  ]
  shared_nodes <- node_set[!node_set %in% sex_specific_nodes]
  message("Sex-specific nodes excluded: ", length(intersect(node_set, sex_specific_nodes)),
          "; shared nodes retained: ", length(shared_nodes))

  female_shared <- .filter_edges(female_edges, shared_nodes, female_edges)
  male_shared <- .filter_edges(male_edges, shared_nodes, male_edges)

  g_female_shared <- .make_graph(female_shared, node_set, dimorphism_LUT, nt_consensus_female)
  g_male_shared   <- .make_graph(male_shared, node_set, dimorphism_LUT, nt_consensus_male)

  # Add any shared_nodes missing from graphs as isolates (preserves full node set)
  for (g_name in c("g_female_shared", "g_male_shared")) {
    g_tmp   <- get(g_name)
    missing <- shared_nodes[!shared_nodes %in% igraph::V(g_tmp)$name]
    if (length(missing) > 0) {
      g_tmp <- igraph::add_vertices(g_tmp, length(missing), name = missing)
      g_tmp <- add_attributes(g_tmp, dimorphism_LUT)
      if (!is.null(nt_consensus_female) && g_name == "g_female_shared")
        g_tmp <- add_nt_attribute(g_tmp, nt_LUT = nt_consensus_female)
      if (!is.null(nt_consensus_male) && g_name == "g_male_shared")
        g_tmp <- add_nt_attribute(g_tmp, nt_LUT = nt_consensus_male)
      assign(g_name, g_tmp)
    }
  }

  # 4. Adjacency matrices
  adj_female        <- .make_adj_matrix(female_sub,    node_set,     weight_attr)
  adj_male          <- .make_adj_matrix(male_sub,    node_set,     weight_attr)
  adj_female_shared <- .make_adj_matrix(female_shared, shared_nodes, weight_attr)
  adj_male_shared   <- .make_adj_matrix(male_shared, shared_nodes, weight_attr)

  # 5. Heatmaps
  if (plot_matrices) {
    plot_connectivity_matrix(g_female,
                              weight_attr = weight_attr,
                              order_rows  = node_set,
                              order_cols  = node_set,
                              row_groups  = row_groups,
                              col_groups  = col_groups,
                              color_scale = color_scale,
                              title       = "Female - full node set")

    plot_connectivity_matrix(g_male,
                              weight_attr = weight_attr,
                              order_rows  = node_set,
                              order_cols  = node_set,
                              row_groups  = row_groups,
                              col_groups  = col_groups,
                              color_scale = color_scale,
                              title       = "Male - full node set")

    plot_connectivity_matrix(g_female_shared,
                              weight_attr = weight_attr,
                              order_rows  = shared_nodes,
                              order_cols  = shared_nodes,
                              color_scale = color_scale,
                              title       = "Female - sex-specific excluded")

    plot_connectivity_matrix(g_male_shared,
                              weight_attr = weight_attr,
                              order_rows  = shared_nodes,
                              order_cols  = shared_nodes,
                              color_scale = color_scale,
                              title       = "Male - sex-specific excluded")
  }

  return(invisible(list(
    g_female              = g_female,
    g_male                = g_male,
    g_female_shared       = g_female_shared,
    g_male_shared         = g_male_shared,
    adj_female            = adj_female,
    adj_male              = adj_male,
    adj_female_shared     = adj_female_shared,
    adj_male_shared       = adj_male_shared,
    female_edges_filtered  = female_sub,
    male_edges_filtered    = male_sub,
    female_shared_filtered = female_shared,
    male_shared_filtered   = male_shared,
    node_set              = node_set,
    shared_nodes          = shared_nodes,
    sex_specific_excluded = intersect(node_set, sex_specific_nodes)
  )))
}
