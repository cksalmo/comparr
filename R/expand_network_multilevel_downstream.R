#' Expand a network downstream from a set of seed nodes, in three threshold-filtered hops
#'
#' Starting from `noi`, follows outgoing edges through three successive hops
#' (Primary, Secondary, Tertiary), at each hop keeping only edges whose weight
#' is at least the given percent of that hop's source node's total output.
#' Nodes reached in more than one hop are tagged with every level they
#' appear in, and are attributed to the earliest level for plotting/summary
#' purposes.
#'
#' @param noi Character vector of seed node names.
#' @param full_edgelist A data frame with columns `From`, `To`, `synapses`.
#' @param primary_threshold Minimum percent of source output required to keep a Primary-hop edge. Default `2`.
#' @param secondary_threshold Minimum percent of source output required to keep a Secondary-hop edge. Default `5`.
#' @param tertiary_threshold Minimum percent of source output required to keep a Tertiary-hop edge. Default `5`.
#' @param print_summary If `TRUE` (default), prints a summary of nodes reached in more than one hop.
#'
#' @return A list with `edges` (deduplicated combined edge table), `nodes`
#'   (per-node level membership and combined `Level` string), `summary_all`,
#'   and `summary_multilevel` (nodes reached via more than one hop).
#'
#' @examples
#' edges <- data.frame(
#'   From = c("seed", "seed", "A", "B"),
#'   To   = c("A", "B", "C", "C"),
#'   synapses = c(80, 20, 50, 50)
#' )
#' expand_network_multilevel_downstream("seed", edges, primary_threshold = 10)
#'
#' @export
expand_network_multilevel_downstream <- function(noi,
                                                   full_edgelist,
                                                   primary_threshold = 2,
                                                   secondary_threshold = 5,
                                                   tertiary_threshold = 5,
                                                   print_summary = TRUE) {
  .expand_network_multilevel(
    noi = noi, full_edgelist = full_edgelist,
    primary_threshold = primary_threshold,
    secondary_threshold = secondary_threshold,
    tertiary_threshold = tertiary_threshold,
    print_summary = print_summary,
    direction = "downstream"
  )
}
