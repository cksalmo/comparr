#' Find nodes receiving strongly from a group of source nodes
#'
#' For each `class_prefixes`-matched receiving node, filters to edges leaving
#' `nodes` where that receiver gets at least `threshold` percent of the
#' source's total output.
#'
#' @param edges A data frame with columns `From`, `To`, `synapses`.
#' @param nodes Character vector of source node names to check outputs from.
#' @param threshold Minimum percent of a source's total output required to
#'   keep an edge. Default `1`.
#' @param class_prefixes Character vector of name prefixes used to split
#'   receivers into groups (e.g. `"DN"` matches any receiver name starting
#'   with `"DN"`). Default `c("DN", "AN", "IN", "MN")`.
#'
#' @return A list: `edges_with_pct` (all edges out of `nodes` with a
#'   `pct_of_output` column, for further ad-hoc filtering), `by_class` (named
#'   list, one filtered/thresholded/sorted table per prefix in
#'   `class_prefixes`), and `summaries` (named list, one per-prefix summary
#'   table - grouped by receiving node, listing which of `nodes` strongly
#'   contribute to it, with `max_pct`/`mean_pct`).
#'
#' @examples
#' edges <- data.frame(
#'   From = c("source1", "source1", "source2"),
#'   To   = c("DNa01", "INx01", "DNa01"),
#'   synapses = c(90, 10, 50)
#' )
#' all_outputs_above_threshold_group(edges, c("source1", "source2"))
#'
#' @export
all_outputs_above_threshold_group <- function(edges, nodes, threshold = 1,
                                               class_prefixes = c("DN", "AN", "IN", "MN")) {
  .above_threshold_group(edges, nodes, threshold, class_prefixes, direction = "out")
}
