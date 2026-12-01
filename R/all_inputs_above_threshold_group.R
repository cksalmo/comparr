#' Find nodes contributing strongly to input for a group of target nodes
#'
#' For each `class_prefixes`-matched source node, filters to edges landing on
#' `nodes` where that source contributes at least `threshold` percent of the
#' target's total input.
#'
#' @param edges A data frame with columns `From`, `To`, `synapses`.
#' @param nodes Character vector of target node names to check inputs into.
#' @param threshold Minimum percent of a target's total input required to keep
#'   an edge. Default `1`.
#' @param class_prefixes Character vector of name prefixes used to split
#'   sources into groups (e.g. `"DN"` matches any source name starting with
#'   `"DN"`). Default `c("DN", "AN", "IN", "MN")`.
#'
#' @return A list: `edges_with_pct` (all edges into `nodes` with a
#'   `pct_of_input` column, for further ad-hoc filtering), `by_class` (named
#'   list, one filtered/thresholded/sorted table per prefix in
#'   `class_prefixes`), and `summaries` (named list, one per-prefix summary
#'   table - grouped by source node, listing which of `nodes` it strongly
#'   contributes to, with `max_pct`/`mean_pct`).
#'
#' @examples
#' edges <- data.frame(
#'   From = c("DNa01", "INx01", "DNa01"),
#'   To   = c("target1", "target1", "target2"),
#'   synapses = c(90, 10, 50)
#' )
#' all_inputs_above_threshold_group(edges, c("target1", "target2"))
#'
#' @export
all_inputs_above_threshold_group <- function(edges, nodes, threshold = 1,
                                              class_prefixes = c("DN", "AN", "IN", "MN")) {
  .above_threshold_group(edges, nodes, threshold, class_prefixes, direction = "in")
}
