#' Read node positions from a Cytoscape network
#'
#' Returns where every node currently sits in Cytoscape, including any
#' changes made by dragging nodes in the GUI. Save the result (e.g. with
#' [utils::write.csv()]) to reuse a hand-tuned layout, and apply it to other
#' graphs with [apply_layout_table()].
#'
#' Requires the RCy3 package and a running Cytoscape session.
#'
#' @param network Network name or SUID. Default `NULL`, the current network.
#'
#' @return A data frame with columns `name`, `x`, `y`.
#'
#' @examples
#' \dontrun{
#' lay <- get_cytoscape_layout("m-f_circuit")
#' write.csv(lay, "m-f_circuit_layout.csv", row.names = FALSE)
#' }
#'
#' @export
get_cytoscape_layout <- function(network = NULL) {

  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  pos <- RCy3::getNodePosition(network = network)

  data.frame(name = rownames(pos),
             x = as.numeric(pos$x_location),
             y = as.numeric(pos$y_location),
             stringsAsFactors = FALSE, row.names = NULL)
}
