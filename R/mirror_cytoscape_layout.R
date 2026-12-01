#' Mirror one side of a Cytoscape network onto the other
#'
#' The manual-layout step for lateralised graphs. Cytoscape can't link two
#' nodes so that moving one moves its mirror, so instead: drag only the
#' `master`-side nodes (`_L`, by default) into place in the Cytoscape GUI,
#' then run this. It reads the current positions, mirrors them with
#' [mirror_layout()] (each `_R` twin goes to the mirror image of its `_L`
#' node, midline nodes go onto the axis), and writes them back.
#'
#' Positions are written to the network's `x_coord`/`y_coord` node columns,
#' so the network's style must map node position from those columns, as the
#' package's shared styles do. For any other style, run
#' [apply_coordinate_mapping()] first. Run this before anything re-applies the
#' style: until then, dragged positions exist only on screen, and re-applying
#' the style moves nodes back to their `x_coord`/`y_coord`.
#'
#' Requires the RCy3 package and a running Cytoscape session.
#'
#' @param network Network name or SUID. Default `NULL`, the current network.
#' @inheritParams mirror_layout
#'
#' @return The mirrored layout (columns `name`, `x`, `y`), invisibly. Save it
#'   to reuse the layout, e.g. on the male and female graphs via
#'   [apply_layout_table()].
#'
#' @examples
#' \dontrun{
#' # after dragging the left-side nodes in Cytoscape:
#' lay <- mirror_cytoscape_layout("m-f_circuit")
#' }
#'
#' @export
mirror_cytoscape_layout <- function(network = NULL, master = c("L", "R"), axis = 0, sep = "_") {

  master <- match.arg(master)

  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  mirrored <- mirror_layout(get_cytoscape_layout(network), master = master, axis = axis, sep = sep)

  RCy3::loadTableData(
    data.frame(name = mirrored$name, x_coord = mirrored$x, y_coord = mirrored$y,
               stringsAsFactors = FALSE),
    data.key.column = "name", table = "node", table.key.column = "name",
    network = network
  )

  invisible(mirrored)
}
