#' Add percent-of-input and percent-of-output columns to a target edge set
#'
#' Computes each edge's weight as a percentage of its source node's total
#' output and its target node's total input, using `full_edges` as the
#' denominator (so a filtered/subsetted `target` is scored against the full
#' connectome, not just the subset).
#'
#' @param target An igraph object or data frame of edges to annotate.
#' @param full_edges A data frame of the complete edge list used to compute
#'   totals, with columns `from_col`, `to_col`, and `full_edge_weight_col`.
#' @param target_weight_col Name of the weight column in `target`. Default `"synapses"`.
#' @param full_edge_weight_col Name of the weight column in `full_edges`. Default `"synapses"`.
#' @param from_col Name of the source-node column. Default `"from"`.
#' @param to_col Name of the target-node column. Default `"to"`.
#'
#' @return `target` with `percent_output` and `percent_input` columns added
#'   (as edge attributes if `target` is an igraph object, as columns otherwise).
#'
#' @examples
#' edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"), synapses = c(10, 5, 20))
#' add_percent_columns(edges, edges)
#'
#' @export
add_percent_columns <- function(target, full_edges,
                                 target_weight_col = "synapses",
                                 full_edge_weight_col = "synapses",
                                 from_col = "from", to_col = "to") {

  if (inherits(target, "igraph")) {
    target_df <- igraph::as_data_frame(target, what = "edges")
    is_graph <- TRUE
  } else {
    target_df <- as.data.frame(target)
    is_graph <- FALSE
  }

  total_output <- full_edges %>%
    dplyr::group_by(!!rlang::sym(from_col)) %>%
    dplyr::summarise(total_output = sum(.data[[full_edge_weight_col]], na.rm = TRUE), .groups = "drop")

  total_input <- full_edges %>%
    dplyr::group_by(!!rlang::sym(to_col)) %>%
    dplyr::summarise(total_input = sum(.data[[full_edge_weight_col]], na.rm = TRUE), .groups = "drop")

  result <- target_df %>%
    dplyr::left_join(total_output, by = dplyr::join_by(from == !!rlang::sym(from_col))) %>%
    dplyr::left_join(total_input, by = dplyr::join_by(to == !!rlang::sym(to_col))) %>%
    dplyr::mutate(
      percent_output = (.data[[target_weight_col]] / total_output) * 100,
      percent_input = (.data[[target_weight_col]] / total_input) * 100
    ) %>%
    dplyr::select(-total_output, -total_input)

  if (is_graph) {
    igraph::E(target)$percent_output <- result$percent_output
    igraph::E(target)$percent_input <- result$percent_input
    return(target)
  } else {
    return(result)
  }
}
