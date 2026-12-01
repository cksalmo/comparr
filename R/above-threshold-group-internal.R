#' Shared implementation for the above-threshold-group functions
#'
#' Internal helper for [all_inputs_above_threshold_group()] and
#' [all_outputs_above_threshold_group()]. The two directions are structurally
#' identical (only the anchor role - `To`/`pct_of_input` for `"in"`,
#' `From`/`pct_of_output` for `"out"` - differs), so the logic exists in one
#' place.
#'
#' @param edges A data frame of edges with `From`, `To`, and `synapses` columns.
#' @param nodes Character vector of anchor node names to compute percentages for.
#' @param threshold Minimum percent (of anchor total) an edge must meet to be kept.
#' @param class_prefixes Character vector of cell-type prefixes to split results by.
#' @param direction `"in"` or `"out"`.
#'
#' @return A list with `edges_with_pct`, `by_class`, and `summaries`.
#' @noRd
.above_threshold_group <- function(edges, nodes, threshold, class_prefixes, direction) {

  if (direction == "in") {
    anchor_col <- "To"; other_col <- "From"; percent_col <- "pct_of_input"
    list_col <- "targets"
  } else {
    anchor_col <- "From"; other_col <- "To"; percent_col <- "pct_of_output"
    list_col <- "sources"
  }

  relevant_edges <- edges[edges[[anchor_col]] %in% nodes, ]

  totals <- relevant_edges %>%
    dplyr::group_by(.data[[anchor_col]]) %>%
    dplyr::summarise(total = sum(synapses), .groups = "drop")

  edges_with_pct <- relevant_edges %>%
    dplyr::left_join(totals, by = anchor_col) %>%
    dplyr::mutate(percent = (synapses / total) * 100) %>%
    dplyr::select(-total) %>%
    dplyr::rename(!!percent_col := percent)

  by_class <- stats::setNames(
    lapply(class_prefixes, function(prefix) {
      edges_with_pct %>%
        dplyr::filter(startsWith(.data[[other_col]], prefix) & .data[[percent_col]] >= threshold) %>%
        dplyr::select(From, To, synapses, dplyr::all_of(percent_col)) %>%
        dplyr::arrange(dplyr::desc(.data[[percent_col]]))
    }),
    class_prefixes
  )

  summaries <- stats::setNames(
    lapply(class_prefixes, function(prefix) {
      df <- by_class[[prefix]]
      if (nrow(df) == 0) {
        return(tibble::tibble(
          "{other_col}" := character(0),
          num_targets = integer(0),
          "{list_col}" := character(0),
          max_pct = numeric(0),
          mean_pct = numeric(0)
        ))
      }
      df %>%
        dplyr::group_by(.data[[other_col]]) %>%
        dplyr::summarise(
          num_targets = dplyr::n(),
          "{list_col}" := paste(.data[[anchor_col]], collapse = ", "),
          max_pct = max(.data[[percent_col]]),
          mean_pct = mean(.data[[percent_col]]),
          .groups = "drop"
        ) %>%
        dplyr::arrange(dplyr::desc(max_pct))
    }),
    class_prefixes
  )

  list(
    edges_with_pct = edges_with_pct,
    by_class = by_class,
    summaries = summaries
  )
}
