#' Find nodes connected to a set of start nodes above a weight threshold
#'
#' Three modes for how the threshold is interpreted:
#' \itemize{
#'   \item `"percent each node"` (default): threshold is a percentage of each
#'     queried node's own total input/output.
#'   \item `"percent_of_partner"`: threshold is a percentage of the *partner*
#'     node's total input/output.
#'   \item `"percent of total"`: threshold is a percentage of the combined
#'     connectivity across all queried nodes.
#' }
#'
#' @param g An igraph object.
#' @param start_nodes Character vector of node names to query. Every name must be a
#'   vertex in `g`, or the function stops and lists the missing ones.
#' @param threshold Minimum percent (0-100) required to include a partner node.
#' @param direction One of `"in"`, `"out"`, `"both"`. Anything else is an error.
#' @param mode One of `"percent each node"`, `"percent_of_partner"`, `"percent of total"`.
#'   Spaces and underscores are interchangeable (e.g. `"percent_each_node"` works too);
#'   any other value is an error.
#' @param weight_attr Name of the edge weight attribute. Default `"synapses"`.
#'
#' @return A data frame of partner nodes meeting the threshold, with weight/percent columns.
#'
#' @examples
#' edges <- data.frame(from = c("A", "B", "C"), to = c("D", "D", "D"), synapses = c(90, 5, 5))
#' g <- igraph::graph_from_data_frame(edges)
#' get_connected_nodes(g, "D", threshold = 50, direction = "in")
#'
#' @export
get_connected_nodes <- function(g, start_nodes, threshold, direction = "both",
                                 mode = "percent each node", weight_attr = "synapses") {

  start_nodes <- as.character(start_nodes)

  # Modes have historically been spelled with spaces ("percent each node") and
  # underscores ("percent_of_partner"), so accept either spelling for all three.
  # Anything else used to fall through every branch and silently return NULL.
  valid_modes <- c("percent_each_node", "percent_of_partner", "percent_of_total")
  mode_key <- gsub("[ _]+", "_", tolower(trimws(mode)))
  if (length(mode) != 1 || !mode_key %in% valid_modes) {
    stop("Unknown mode '", paste(mode, collapse = ", "), "'. Use one of: ",
         "\"percent each node\", \"percent_of_partner\", \"percent of total\" ",
         "(spaces or underscores both work).", call. = FALSE)
  }

  if (length(direction) != 1 || !direction %in% c("in", "out", "both")) {
    stop("Unknown direction '", paste(direction, collapse = ", "),
         "'. Use \"in\", \"out\", or \"both\".", call. = FALSE)
  }

  # Catch misspelled or missing node names here, instead of igraph's vague
  # "Invalid vertex names" from deep inside incident()
  missing_nodes <- setdiff(start_nodes, igraph::V(g)$name)
  if (length(missing_nodes) > 0) {
    stop("Not a node in g: ", paste0("'", missing_nodes, "'", collapse = ", "),
         ". Check the spelling, and whether it was filtered out before building g.",
         call. = FALSE)
  }

  if (mode_key == "percent_each_node") {

    if (direction %in% c("in", "both")) {
      input_results <- lapply(start_nodes, function(node) {
        incoming_edges <- igraph::incident(g, node, mode = "in")
        if (length(incoming_edges) == 0) return(NULL)
        total_input <- sum(igraph::edge_attr(g, weight_attr, incoming_edges))
        edge_df <- igraph::as_data_frame(g, what = "edges")[incoming_edges, ]
        edge_df %>%
          dplyr::mutate(
            queried_node = node,
            partner_node = from,
            weight = .data[[weight_attr]],
            percent = (weight / total_input) * 100
          ) %>%
          dplyr::filter(percent >= threshold) %>%
          dplyr::select(queried_node, partner_node, weight, percent)
      })
      input_df <- dplyr::bind_rows(input_results)
    } else {
      input_df <- NULL
    }

    if (direction %in% c("out", "both")) {
      output_results <- lapply(start_nodes, function(node) {
        outgoing_edges <- igraph::incident(g, node, mode = "out")
        if (length(outgoing_edges) == 0) return(NULL)
        total_output <- sum(igraph::edge_attr(g, weight_attr, outgoing_edges))
        edge_df <- igraph::as_data_frame(g, what = "edges")[outgoing_edges, ]
        edge_df %>%
          dplyr::mutate(
            queried_node = node,
            partner_node = to,
            weight = .data[[weight_attr]],
            percent = (weight / total_output) * 100
          ) %>%
          dplyr::filter(percent >= threshold) %>%
          dplyr::select(queried_node, partner_node, weight, percent)
      })
      output_df <- dplyr::bind_rows(output_results)
    } else {
      output_df <- NULL
    }

    return(dplyr::bind_rows(input_df, output_df) %>% dplyr::arrange(queried_node, dplyr::desc(percent)))

  } else if (mode_key == "percent_of_partner") {

    all_edges <- igraph::as_data_frame(g, what = "edges")

    if (direction %in% c("out", "both")) {
      out_results <- lapply(start_nodes, function(node) {
        outgoing_edges <- igraph::incident(g, node, mode = "out")
        if (length(outgoing_edges) == 0) return(NULL)
        edge_df <- all_edges[outgoing_edges, ]
        edge_df %>%
          dplyr::rowwise() %>%
          dplyr::mutate(
            queried_node = node,
            partner_node = to,
            weight = .data[[weight_attr]],
            total_partner_input = sum(igraph::edge_attr(g, weight_attr, igraph::incident(g, to, mode = "in"))),
            percent = (weight / total_partner_input) * 100
          ) %>%
          dplyr::ungroup() %>%
          dplyr::filter(percent >= threshold) %>%
          dplyr::select(queried_node, partner_node, weight, total_partner_input, percent)
      })
      out_df <- dplyr::bind_rows(out_results)
    } else {
      out_df <- NULL
    }

    if (direction %in% c("in", "both")) {
      in_results <- lapply(start_nodes, function(node) {
        incoming_edges <- igraph::incident(g, node, mode = "in")
        if (length(incoming_edges) == 0) return(NULL)
        edge_df <- all_edges[incoming_edges, ]
        edge_df %>%
          dplyr::rowwise() %>%
          dplyr::mutate(
            queried_node = node,
            partner_node = from,
            weight = .data[[weight_attr]],
            total_partner_output = sum(igraph::edge_attr(g, weight_attr, igraph::incident(g, from, mode = "out"))),
            percent = (weight / total_partner_output) * 100
          ) %>%
          dplyr::ungroup() %>%
          dplyr::filter(percent >= threshold) %>%
          dplyr::select(queried_node, partner_node, weight, total_partner_output, percent)
      })
      in_df <- dplyr::bind_rows(in_results)
    } else {
      in_df <- NULL
    }

    return(dplyr::bind_rows(out_df, in_df) %>% dplyr::arrange(queried_node, dplyr::desc(percent)))

  } else if (mode_key == "percent_of_total") {

    all_edges <- igraph::as_data_frame(g, what = "edges")

    if (direction == "in") {
      relevant_edges <- all_edges %>% dplyr::filter(to %in% start_nodes)
      total_input <- sum(relevant_edges[[weight_attr]])
      result <- relevant_edges %>%
        dplyr::group_by(from) %>%
        dplyr::summarise(weight = sum(.data[[weight_attr]]), .groups = "drop") %>%
        dplyr::mutate(percent_of_input = (weight / total_input) * 100) %>%
        dplyr::filter(percent_of_input >= threshold) %>%
        dplyr::rename(partner_node = from) %>%
        dplyr::arrange(dplyr::desc(percent_of_input))

    } else if (direction == "out") {
      relevant_edges <- all_edges %>% dplyr::filter(from %in% start_nodes)
      total_output <- sum(relevant_edges[[weight_attr]])
      result <- relevant_edges %>%
        dplyr::group_by(to) %>%
        dplyr::summarise(weight = sum(.data[[weight_attr]]), .groups = "drop") %>%
        dplyr::mutate(percent_of_output = (weight / total_output) * 100) %>%
        dplyr::filter(percent_of_output >= threshold) %>%
        dplyr::rename(partner_node = to) %>%
        dplyr::arrange(dplyr::desc(percent_of_output))

    } else if (direction == "both") {
      incoming <- all_edges %>%
        dplyr::filter(to %in% start_nodes) %>%
        dplyr::group_by(from) %>%
        dplyr::summarise(weight = sum(.data[[weight_attr]]), .groups = "drop") %>%
        dplyr::rename(node = from)

      outgoing <- all_edges %>%
        dplyr::filter(from %in% start_nodes) %>%
        dplyr::group_by(to) %>%
        dplyr::summarise(weight = sum(.data[[weight_attr]]), .groups = "drop") %>%
        dplyr::rename(node = to)

      total_connectivity <- sum(all_edges %>%
                                   dplyr::filter(to %in% start_nodes | from %in% start_nodes) %>%
                                   dplyr::pull(!!weight_attr))

      result <- dplyr::bind_rows(incoming, outgoing) %>%
        dplyr::group_by(node) %>%
        dplyr::summarise(weight = sum(weight), .groups = "drop") %>%
        dplyr::mutate(percent_of_total = (weight / total_connectivity) * 100) %>%
        dplyr::filter(percent_of_total >= threshold, !node %in% start_nodes) %>%
        dplyr::rename(partner_node = node) %>%
        dplyr::arrange(dplyr::desc(percent_of_total))
    }

    return(result)
  }
}
