#' Compute per-edge loop angles for plotting self-loops on the coi hubs
#'
#' Internal helper for [run_three_panel_comparison()]. Computes per-edge
#' `edge.loop.angle` values for igraph plotting - only self-loops on the coi
#' hubs get a non-default angle (left hub curves left, right hub curves right).
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`.
#' @param coi Cell type of interest (hub prefix).
#'
#' @return A numeric vector of loop angles, one per edge in `g`.
#' @noRd
set_loop_angles <- function(g, coi) {
  if (igraph::ecount(g) == 0) return(numeric(0))

  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")

  edge_list <- igraph::as_edgelist(g)
  loop_angles <- rep(0, igraph::ecount(g))

  for (i in seq_len(nrow(edge_list))) {
    from_node <- edge_list[i, 1]
    to_node <- edge_list[i, 2]

    if (from_node == to_node) {
      if (from_node == left_hub) {
        loop_angles[i] <- pi
      } else if (from_node == right_hub) {
        loop_angles[i] <- 0
      } else {
        loop_angles[i] <- pi / 2
      }
    }
  }

  loop_angles
}
