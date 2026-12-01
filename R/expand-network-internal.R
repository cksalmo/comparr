#' Shared implementation for the multilevel network expansion functions
#'
#' Internal helper for [expand_network_multilevel_downstream()] and
#' [expand_network_multilevel_upstream()]. The two directions are mirror
#' images of each other (`From`/`To` and output/input swapped throughout);
#' this internal helper parameterizes that swap so the logic exists in
#' exactly one place.
#'
#' @param noi Character vector (or igraph vertex sequence) of nodes of interest to expand from.
#' @param full_edgelist A data frame of edges with `From`, `To`, and `synapses` columns.
#' @param primary_threshold Minimum percent for the first expansion level.
#' @param secondary_threshold Minimum percent for the second expansion level.
#' @param tertiary_threshold Minimum percent for the third expansion level.
#' @param print_summary If `TRUE`, message() a summary of multilevel nodes.
#' @param direction `"downstream"` or `"upstream"`.
#'
#' @return A list with `edges`, `nodes`, `summary_all`, and `summary_multilevel`.
#' @noRd
.expand_network_multilevel <- function(noi, full_edgelist,
                                        primary_threshold, secondary_threshold, tertiary_threshold,
                                        print_summary, direction) {

  if (direction == "downstream") {
    anchor_col <- "From"; partner_col <- "To"; percent_col <- "percent_output"
  } else {
    anchor_col <- "To"; partner_col <- "From"; percent_col <- "percent_input"
  }

  expand_single <- function(current_nodes, threshold_percent = NULL) {
    if (inherits(current_nodes, "igraph.vs")) {
      current_nodes <- as.character(current_nodes$name)
    }

    relevant_edges <- full_edgelist[
      full_edgelist[[anchor_col]] %in% current_nodes &
        !(full_edgelist[[partner_col]] %in% current_nodes),
    ]

    totals <- full_edgelist %>%
      dplyr::group_by(.data[[anchor_col]]) %>%
      dplyr::summarise(total = sum(synapses), .groups = "drop")

    relevant_edges <- relevant_edges %>%
      dplyr::mutate(
        total = totals$total[match(.data[[anchor_col]], totals[[anchor_col]])],
        percent = (synapses / total) * 100
      )

    if (!is.null(threshold_percent)) {
      relevant_edges <- relevant_edges %>% dplyr::filter(percent >= threshold_percent)
    }

    relevant_edges %>%
      dplyr::select(From, To, percent) %>%
      dplyr::arrange(dplyr::desc(percent)) %>%
      dplyr::rename(!!percent_col := percent)
  }

  expanded_primary <- expand_single(noi, primary_threshold) %>%
    dplyr::mutate(Primary = TRUE, Secondary = FALSE, Tertiary = FALSE)

  expanded_secondary <- expand_single(expanded_primary[[partner_col]], secondary_threshold) %>%
    dplyr::mutate(Primary = FALSE, Secondary = TRUE, Tertiary = FALSE)

  expanded_tertiary <- expand_single(expanded_secondary[[partner_col]], tertiary_threshold) %>%
    dplyr::mutate(Primary = FALSE, Secondary = FALSE, Tertiary = TRUE)

  df_combined <- rbind(expanded_primary, expanded_secondary, expanded_tertiary)

  g_temp <- igraph::graph_from_data_frame(df_combined, directed = TRUE)
  g_temp <- igraph::simplify(
    g_temp, remove.multiple = TRUE,
    edge.attr.comb = stats::setNames(
      as.list(rep("first", 4)),
      c(percent_col, "Primary", "Secondary", "Tertiary")
    )
  )

  df_edges <- igraph::as_data_frame(g_temp, what = "edges")

  # igraph::as_data_frame always names the first two columns "from"/"to"
  # (lowercase), regardless of what the source columns were called.
  group_col <- if (direction == "downstream") "to" else "from"
  label_col <- partner_col  # "To" or "From" - the public-facing capitalized name

  df_nodes <- df_edges %>%
    dplyr::group_by(.data[[group_col]]) %>%
    dplyr::summarise(
      Primary = any(Primary), Secondary = any(Secondary), Tertiary = any(Tertiary),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Level = paste(ifelse(Primary, "1", ""), ifelse(Secondary, "2", ""), ifelse(Tertiary, "3", ""), sep = ","),
      Level = gsub("^,+|,+$", "", Level),
      Level = gsub(",+", ",", Level)
    ) %>%
    dplyr::rename(!!label_col := !!group_col)

  summary_multilevel <- df_nodes %>%
    dplyr::filter(Level %in% c("1,2", "1,3", "2,3", "1,2,3")) %>%
    dplyr::group_by(Level) %>%
    dplyr::summarise(
      nodes = paste(unique(.data[[label_col]]), collapse = ", "),
      count = dplyr::n_distinct(.data[[label_col]]),
      .groups = "drop"
    ) %>%
    dplyr::arrange(Level)

  summary_all <- df_nodes %>%
    dplyr::group_by(Level) %>%
    dplyr::summarise(
      nodes = paste(unique(.data[[label_col]]), collapse = ", "),
      count = dplyr::n_distinct(.data[[label_col]]),
      .groups = "drop"
    ) %>%
    dplyr::arrange(Level)

  if (print_summary && nrow(summary_multilevel) > 0) {
    role_word <- if (direction == "downstream") "receiving" else "making"
    metric_word <- if (direction == "downstream") "outputs" else "inputs"
    for (i in seq_len(nrow(summary_multilevel))) {
      level <- summary_multilevel$Level[i]
      count <- summary_multilevel$count[i]
      nodes <- summary_multilevel$nodes[i]
      description <- dplyr::case_when(
        level == "1,2"   ~ sprintf("Nodes %s both Primary and Secondary %s", role_word, metric_word),
        level == "1,3"   ~ sprintf("Nodes %s both Primary and Tertiary %s", role_word, metric_word),
        level == "2,3"   ~ sprintf("Nodes %s both Secondary and Tertiary %s", role_word, metric_word),
        level == "1,2,3" ~ sprintf("Nodes %s Primary, Secondary and Tertiary %s", role_word, metric_word),
        TRUE ~ "Unknown"
      )
      message(sprintf("%s (%d nodes): %s", description, count, nodes))
    }
  }

  list(
    edges = df_edges,
    nodes = df_nodes,
    summary_all = summary_all,
    summary_multilevel = summary_multilevel
  )
}
