#' Color graph vertices by hub connectivity role and dimorphism
#'
#' Internal helper for [run_three_panel_comparison()]. Colors graph vertices
#' by connectivity role relative to the two coi hubs (shared vs. only-left
#' vs. only-right) combined with dimorphism classification (via
#' [add_attributes()]).
#'
#' @param g An igraph object.
#' @param left_hub Name of the left (female) hub vertex.
#' @param right_hub Name of the right (male) hub vertex.
#' @param coi Cell type of interest (hub prefix).
#' @param dimorphism_LUT A data frame with columns `cell_type` and `dimorphism`.
#'
#' @return `g` with a `color` vertex attribute added.
#' @noRd
classify_hub_neighbors <- function(g, left_hub, right_hub, coi, dimorphism_LUT) {

  if (!left_hub %in% igraph::V(g)$name && !right_hub %in% igraph::V(g)$name) {
    warning("Neither hub node found in graph, skipping classification")
    return(g)
  }

  if (igraph::is_directed(g)) {
    neighbors_left <- if (left_hub %in% igraph::V(g)$name) {
      igraph::union(
        igraph::V(g)[igraph::neighbors(g, left_hub, mode = "in")]$name,
        igraph::V(g)[igraph::neighbors(g, left_hub, mode = "out")]$name
      )
    } else character(0)

    neighbors_right <- if (right_hub %in% igraph::V(g)$name) {
      igraph::union(
        igraph::V(g)[igraph::neighbors(g, right_hub, mode = "in")]$name,
        igraph::V(g)[igraph::neighbors(g, right_hub, mode = "out")]$name
      )
    } else character(0)

  } else {
    neighbors_left  <- if (left_hub  %in% igraph::V(g)$name) igraph::V(g)[igraph::neighbors(g, left_hub)]$name  else character(0)
    neighbors_right <- if (right_hub %in% igraph::V(g)$name) igraph::V(g)[igraph::neighbors(g, right_hub)]$name else character(0)
  }

  shared_nodes <- intersect(neighbors_left, neighbors_right)
  only_left <- setdiff(neighbors_left, c(shared_nodes, right_hub))
  only_right <- setdiff(neighbors_right, c(shared_nodes, left_hub))

  g <- add_attributes(g, dimorphism_LUT)

  igraph::V(g)$color <- "grey90"

  igraph::V(g)$color[igraph::V(g)$dimorphism == "Dimorphic"] <- "#ff44ff"
  igraph::V(g)$color[igraph::V(g)$dimorphism == "Known Dimorphic"] <- "#ff44ff"
  igraph::V(g)$color[igraph::V(g)$dimorphism == "Potentially Sex Specific"] <- "darkorange"
  igraph::V(g)$color[igraph::V(g)$dimorphism == "Potentially Dimorphic"] <- "gray60"
  igraph::V(g)$color[igraph::V(g)$dimorphism == "Sex Specific" & igraph::V(g)$name %in% only_right] <- "#4444ff"
  igraph::V(g)$color[igraph::V(g)$dimorphism == "Sex Specific" & igraph::V(g)$name %in% only_left] <- "#ff4400"
  igraph::V(g)$color[igraph::V(g)$dimorphism == "Known Sex Specific" & igraph::V(g)$name %in% only_right] <- "#4444ff"
  igraph::V(g)$color[igraph::V(g)$dimorphism == "Known Sex Specific" & igraph::V(g)$name %in% only_left] <- "#ff4400"

  g
}
