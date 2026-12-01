#' Add a neurotransmitter attribute from a lookup table
#'
#' Existing `nt` values are preserved; only missing/uninformative values
#' (`NA`, `""`, or `"unknown"`) are filled in from `nt_LUT`. This matters in
#' particular for graphs built by [amalgamate_nodes()]: amalgamated node
#' names (e.g. `"Isomorphic INs"`) never appear in `nt_LUT` (which is keyed
#' by raw, pre-amalgamation `cell_type`), so calling this on an already-
#' amalgamated graph used to silently overwrite the real, already-computed
#' `nt` (including composite `"mixed (...)"` values) with `NA` - it's now
#' safe to call at any pipeline stage, including after amalgamation, without
#' needing to remember to skip it. Mirrors [add_attributes()]'s
#' preserve-existing-values behavior for `super_class`/`dimorphism`.
#'
#' @param x An igraph object or data frame.
#' @param nt_LUT A data frame with columns `cell_type` and a neurotransmitter column (see `nt`).
#' @param cell_type Name of the cell-type column in `nt_LUT`. Default `"cell_type"`.
#' @param nt Name of the neurotransmitter column in `nt_LUT`. Default `"consensus_neurotransmitter"`.
#'
#' @return `x` with an `nt` vertex/edge attribute (igraph) or `nt` column (data frame) added.
#'
#' @examples
#' edges <- data.frame(from = "A", to = "B", synapses = 5)
#' g <- igraph::graph_from_data_frame(edges)
#' lut <- data.frame(cell_type = c("A", "B"), consensus_neurotransmitter = c("gaba", "acetylcholine"))
#' add_nt_attribute(g, lut)
#'
#' @export
add_nt_attribute <- function(x, nt_LUT, cell_type = "cell_type", nt = "consensus_neurotransmitter") {

  # NA/""/"unknown" are treated as "nothing real here yet" and eligible to be
  # filled in; anything else (a real NT name, or a composite "mixed (...)"
  # value from amalgamate_nodes()) is preserved as-is, never overwritten.
  is_uninformative <- function(v) is.na(v) | v == "" | v == "unknown"

  if (inherits(x, "igraph")) {
    looked_up_vertex_nt <- nt_LUT[[nt]][match(igraph::V(x)$name, nt_LUT[[cell_type]])]
    existing_vertex_nt  <- igraph::vertex_attr(x, "nt")
    if (is.null(existing_vertex_nt)) existing_vertex_nt <- rep(NA_character_, length(igraph::V(x)$name))
    igraph::V(x)$nt <- ifelse(!is_uninformative(existing_vertex_nt), existing_vertex_nt, looked_up_vertex_nt)

    edge_list <- igraph::as_edgelist(x)
    looked_up_edge_nt <- nt_LUT[[nt]][match(edge_list[, 1], nt_LUT[[cell_type]])]
    existing_edge_nt  <- igraph::edge_attr(x, "nt")
    if (is.null(existing_edge_nt)) existing_edge_nt <- rep(NA_character_, igraph::ecount(x))
    igraph::E(x)$nt <- ifelse(!is_uninformative(existing_edge_nt), existing_edge_nt, looked_up_edge_nt)

    return(x)
  }

  nt_lookup <- nt_LUT %>%
    dplyr::select(dplyr::all_of(c(cell_type, nt))) %>%
    dplyr::rename(.nt_lookup = dplyr::all_of(nt))

  x <- x %>% dplyr::left_join(nt_lookup, by = cell_type)

  if (nt %in% names(x)) {
    x[[nt]] <- ifelse(!is_uninformative(x[[nt]]), x[[nt]], x[[".nt_lookup"]])
  } else {
    x[[nt]] <- x[[".nt_lookup"]]
  }
  x[[".nt_lookup"]] <- NULL

  x
}
