#' Scale a graph's percent-weight edge attributes so the heaviest edge equals a fixed value
#'
#' @param graph An igraph object with `percent_output`/`percent_input` edge attributes
#'   (see [add_percent_columns()]).
#' @param scale_heaviest_to Value the heaviest edge should be scaled to. Default `35`.
#' @param percent_output Name of the percent-output edge attribute. Default `"percent_output"`.
#' @param percent_input Name of the percent-input edge attribute. Default `"percent_input"`.
#'
#' @return `graph` with two new edge attributes, `scaled_within_graph_<percent_output>`
#'   and `scaled_within_graph_<percent_input>`.
#'
#' @examples
#' edges <- data.frame(from = c("A", "A"), to = c("B", "C"),
#'                      percent_output = c(60, 40), percent_input = c(100, 100))
#' g <- igraph::graph_from_data_frame(edges)
#' scale_percent_within_graph(g)
#'
#' @export
scale_percent_within_graph <- function(graph, scale_heaviest_to = 35,
                                        percent_output = "percent_output",
                                        percent_input = "percent_input") {

  max_weight_output <- max(igraph::edge_attr(graph, percent_output), na.rm = TRUE)
  max_weight_input <- max(igraph::edge_attr(graph, percent_input), na.rm = TRUE)

  graph <- igraph::set_edge_attr(graph, paste0("scaled_within_graph_", percent_output),
                                  value = (igraph::edge_attr(graph, percent_output) / max_weight_output) * scale_heaviest_to)
  graph <- igraph::set_edge_attr(graph, paste0("scaled_within_graph_", percent_input),
                                  value = (igraph::edge_attr(graph, percent_input) / max_weight_input) * scale_heaviest_to)

  graph
}
