#' Expand amalgamation groups to left/right groups
#'
#' Turns the `amalgamation_groups` list for [amalgamate_nodes()] into one
#' group per side, so a lateralised graph (see [lateralize_type_edges()])
#' gets a left and a right amalgamated node: `"Group" = c("A", "B")` becomes
#' `"Group_L" = c("A_L", "B_L")` and `"Group_R" = c("A_R", "B_R")`. The `_L`/
#' `_R` group names follow the same rule as node names, so
#' [layout_symmetric()] and [mirror_layout()] treat the amalgamated nodes as
#' a mirror pair.
#'
#' Midline cell types aren't split. A group made only of midline types is
#' kept as it is. A group that mixes both keeps its midline members together
#' in a group with the plain name, next to the `_L` and `_R` groups, and a
#' message says so.
#'
#' @param groups A named list: new node name -> character vector of cell types.
#' @param midline Optional data frame with a `cell_type` column listing
#'   unpaired midline cell types. If `NULL`, a warning is given and every
#'   group is split.
#' @param sep Separator before the side letter. Default `"_"`.
#'
#' @return A named list in the same format as `groups`.
#'
#' @examples
#' groups <- list("Dimorphic INs" = c("IN06A064", "INXXX209"))
#' lateralize_groups(groups, midline = data.frame(cell_type = character(0)))
#'
#' @export
lateralize_groups <- function(groups, midline = NULL, sep = "_") {

  if (!is.list(groups) || is.null(names(groups)) || any(names(groups) == "")) {
    stop("`groups` must be a named list of character vectors.", call. = FALSE)
  }

  midline_types <- .midline_types(midline, "lateralize_groups")
  .check_no_side_suffix(unlist(groups), sep)
  .check_no_side_suffix(names(groups), sep, what = "group names")

  out <- list()
  for (group in names(groups)) {
    members <- as.character(groups[[group]])
    mid <- intersect(members, midline_types)
    bilateral <- setdiff(members, midline_types)

    if (length(bilateral) > 0) {
      out[[paste0(group, sep, "L")]] <- paste0(bilateral, sep, "L")
      out[[paste0(group, sep, "R")]] <- paste0(bilateral, sep, "R")
    }
    if (length(mid) > 0) {
      out[[group]] <- mid
      if (length(bilateral) > 0) {
        message("Group '", group, "' mixes midline and bilateral cell types; its midline ",
                "members (", paste(mid, collapse = ", "), ") form their own group '",
                group, "' next to '", group, sep, "L' and '", group, sep, "R'.")
      }
    }
  }
  out
}
