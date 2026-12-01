#' Set the hub nodes' neurotransmitter, and that of their outgoing edges
#'
#' Hub nodes are named `"<coi>F"`/`"<coi>M"`, so a plain cell-type lookup
#' (as in [add_nt_attribute()]) never matches them and leaves their `nt` as
#' `NA`. This looks up the plain `coi` instead. Each hub prefers its own
#' per-dataset table if given, falling back to the general `nt_consensus`.
#'
#' A hub is left unchanged if its table has no row for `coi`, or has several
#' different NT values for it (reported with a message, since there's no
#' single right answer to pick).
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param coi Cell type of interest (hub prefix).
#' @param nt_consensus General NT table (columns `cell_type`,
#'   `consensus_neurotransmitter`), used for either hub without its own table.
#' @param nt_consensus_female,nt_consensus_male Optional per-hub NT tables.
#'
#' @return `g` with hub vertex `nt` and hub outgoing edge `nt` set where found.
#' @noRd
.add_hub_nt <- function(g, coi, nt_consensus = NULL,
                        nt_consensus_female = NULL, nt_consensus_male = NULL) {
  if (is.null(coi)) return(g)

  hub_luts <- list(
    F = if (!is.null(nt_consensus_female)) nt_consensus_female else nt_consensus,
    M = if (!is.null(nt_consensus_male)) nt_consensus_male else nt_consensus
  )

  for (suffix in names(hub_luts)) {
    lut <- hub_luts[[suffix]]
    if (is.null(lut)) next

    value <- unique(lut$consensus_neurotransmitter[lut$cell_type == coi])
    value <- value[!is.na(value)]
    if (length(value) == 0) next
    if (length(value) > 1) {
      message("Hub ", coi, suffix, " has several NT values (",
              paste(value, collapse = ", "), "); leaving its nt unchanged.")
      next
    }

    hub <- paste0(coi, suffix)
    from_nodes <- igraph::ends(g, igraph::E(g), names = TRUE)[, 1]
    igraph::V(g)[igraph::V(g)$name == hub]$nt <- value
    igraph::E(g)[from_nodes == hub]$nt <- value
  }

  g
}
