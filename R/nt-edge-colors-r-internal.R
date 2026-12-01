#' Neurotransmitter groups and colours for edges in the base-R plots
#'
#' Same groups as the Cytoscape NT styling in `.apply_nt_edge_styling()`
#' (GABA/glutamate together, acetylcholine, monoamines, unknown), but with
#' darker greys: base R can't vary arrowhead shape, so colour alone has to
#' tell monoamines apart from unknown, and Cytoscape's light grey is nearly
#' invisible at the plots' edge transparency.
#'
#' @return A data frame with one row per group: `label` (legend text),
#'   `color` (hex, no alpha), and `nts` (list column of lowercase NT values).
#' @noRd
.nt_edge_palette_r <- function() {
  data.frame(
    label = c("GABA/Glutamate", "Acetylcholine", "Monoamine", "Unknown"),
    color = c("#000000", "#029902", "#737373", "#BFBFBF"),
    nts = I(list(
      c("gaba", "glutamate"),
      "acetylcholine",
      c("serotonin", "octopamine", "dopamine", "histamine", "tyramine"),
      c("unknown", "unclear")
    )),
    stringsAsFactors = FALSE
  )
}

#' Map edge NT values to the base-R plot colours
#'
#' @param nt Character vector of NT values (case-insensitive). `NA`, `""`,
#'   and anything not in `.nt_edge_palette_r()` get the "Unknown" colour.
#'
#' @return Character vector of hex colours, the same length as `nt`.
#' @noRd
.color_r_edges <- function(nt) {
  palette <- .nt_edge_palette_r()
  lookup <- stats::setNames(rep(palette$color, lengths(palette$nts)), unlist(palette$nts))
  cols <- unname(lookup[tolower(as.character(nt))])
  cols[is.na(cols)] <- palette$color[palette$label == "Unknown"]
  cols
}
