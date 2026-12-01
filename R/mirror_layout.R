#' Make a layout symmetric by mirroring one side onto the other
#'
#' For every node on the `master` side (names ending `_L`, by default), puts
#' its twin (`_R`) at the mirror-image position across a vertical axis, at
#' the same height. Midline nodes (no side suffix) are moved onto the axis,
#' keeping their height. Nodes whose twin isn't in the layout are left where
#' they are, and non-master nodes are only ever moved to match their twin.
#'
#' Use it after adjusting positions by hand: move only the master side, then
#' mirror. [mirror_cytoscape_layout()] does this directly on a network in
#' Cytoscape.
#'
#' @param layout A data frame with columns `name`, `x`, `y`, e.g. from
#'   [layout_symmetric()] or [get_cytoscape_layout()].
#' @param master Side whose positions are kept: `"L"` (default) or `"R"`.
#' @param axis x position of the vertical mirror axis. Default `0`, which is
#'   where [layout_symmetric()] puts it.
#' @param sep Separator before the side letter. Default `"_"`.
#'
#' @return `layout` with updated `x` and `y`.
#'
#' @examples
#' lay <- data.frame(name = c("DNa_L", "DNa_R", "VUM"), x = c(-150, 90, 12), y = c(0, 40, 300))
#' mirror_layout(lay)
#'
#' @export
mirror_layout <- function(layout, master = c("L", "R"), axis = 0, sep = "_") {

  master <- match.arg(master)
  if (!is.data.frame(layout) || !all(c("name", "x", "y") %in% names(layout))) {
    stop("`layout` must be a data frame with columns name, x, y.", call. = FALSE)
  }
  if (!is.numeric(axis) || length(axis) != 1 || is.na(axis)) {
    stop("`axis` must be a single number.", call. = FALSE)
  }

  names <- as.character(layout$name)
  side <- .node_side(names, sep)

  master_idx <- which(side == master)
  twin_idx <- match(.twin_name(names[master_idx], sep), names)
  has_twin <- !is.na(twin_idx)

  out <- layout
  out$x[twin_idx[has_twin]] <- 2 * axis - layout$x[master_idx[has_twin]]
  out$y[twin_idx[has_twin]] <- layout$y[master_idx[has_twin]]
  out$x[side == "M"] <- axis

  out
}
