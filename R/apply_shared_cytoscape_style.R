#' Apply a pre-built shared style to one network, with hub node sizing
#'
#' TEST FUNCTION: the per-network counterpart to
#' [build_shared_cytoscape_style()]. Enlarges the coi hub nodes via a direct
#' node-name bypass (`RCy3::setNodeSizeBypass()`, computed purely from `coi` -
#' no need to fetch that network's full node list, unlike a discrete
#' size-by-name mapping), applies the already-built shared style, and
#' optionally offsets the hub nodes horizontally. These are the only
#' genuinely per-network operations: hub sizing/offset are per-node
#' overrides (not style rules), and applying a style is inherently
#' network-specific. Everything else (shape/color/label/position rules) was
#' already built once by [build_shared_cytoscape_style()].
#'
#' @param network_suid Cytoscape network SUID.
#' @param coi Cell type of interest (hub nodes: `paste0(coi, "F"/"M")`).
#' @param style_name Name of the pre-built style, from [build_shared_cytoscape_style()].
#' @param hub_size Size for hub (coi F/M) nodes.
#' @param hub_x_offset If you want to move the F and M hub nodes (i.e. coi) outward some.
#'
#' @return `NULL`, invisibly; called for its side effect on the Cytoscape network.
#'
#' @examples
#' \dontrun{
#' apply_shared_cytoscape_style(network_suid, coi = "DNp13", style_name = "DNp13_style")
#' }
#'
#' @export
apply_shared_cytoscape_style <- function(network_suid, coi, style_name,
                                          hub_size = 80, hub_x_offset = 0) {

  # Check if RCy3 is installed
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  cat("  - Applying style to network", network_suid, "...\n")

  hub_nodes <- c(paste0(coi, "F"), paste0(coi, "M"))

  tryCatch({
    RCy3::setNodeSizeBypass(
      node.names = hub_nodes,
      new.sizes  = hub_size,
      network    = network_suid
    )
  }, error = function(e) {
    cat("    - Could not set hub node sizes:", conditionMessage(e), "\n")
  })

  RCy3::setVisualStyle(style_name, network = network_suid)

  # Hub position offset - reads each hub's CURRENT x_coord (as just placed by
  # the style's position passthrough mapping) and nudges it outward. This
  # must happen after setVisualStyle() above, and per-network, since it reads
  # and writes that specific network's own node table data.
  if (hub_x_offset != 0) {
    tryCatch({
      node_tbl <- RCy3::getTableColumns(
        table   = "node",
        columns = c("name", "x_coord"),
        network = network_suid
      )
      f_x <- node_tbl$x_coord[node_tbl$name == paste0(coi, "F")] - hub_x_offset
      m_x <- node_tbl$x_coord[node_tbl$name == paste0(coi, "M")] + hub_x_offset
      RCy3::loadTableData(
        data            = data.frame(name = hub_nodes, x_coord = c(f_x, m_x)),
        data.key.column = "name",
        table           = "node",
        network         = network_suid
      )
    }, error = function(e) {
      cat("    - Could not set hub position offset:", conditionMessage(e), "\n")
    })
  }
}
