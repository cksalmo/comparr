#' Mirror hand-edited node colour and size onto each node's twin
#'
#' The styling counterpart of [mirror_cytoscape_layout()]. Change a node's
#' colour or size by hand in the Cytoscape GUI (a *bypass*: the Style panel's
#' Bypass column), then run this to give its mirror twin (`X_L` <-> `X_R`)
#' the same value. Midline nodes have no twin and are left alone.
#'
#' @section Which node of a pair is copied:
#' Each run saves every paired node's values in columns of the network's node
#' table, one per property (`mirror_last_NODE_FILL_COLOR`, etc.). The next
#' run compares each node with those saved values, so it knows which nodes
#' you've changed since:
#' * if you changed one node of a pair, it's copied onto the other,
#'   whichever side it's on, as often as you like;
#' * if you changed both, the `master` side wins;
#' * removing an edit counts as a change: if you remove a colour or size
#'   edit from one node, it's removed from its twin too, so both go back to
#'   what the style gives them.
#'
#' The first run on a network has nothing saved to compare with. It falls
#' back to copying whichever node of a pair has been edited by hand (has a
#' bypass), with the `master` side winning if both have. The same happens if
#' the `mirror_last_` columns are deleted, which is how to make the function
#' forget its saved state. The columns are per network, so they don't come
#' along with [copy_cytoscape_layout()].
#'
#' Twins that differ only because of the style (e.g. different `dimorphism`
#' values) are left alone and listed in a message, so values that come from
#' the style are never frozen in as bypasses. Bypasses are kept when a style
#' is re-applied.
#'
#' Requires the RCy3 package and a running Cytoscape session.
#'
#' @param network Network name or SUID. Default `NULL`, the current network.
#' @param properties Node visual properties to mirror. Default fill colour,
#'   width, height and size (with Cytoscape's "lock node width and height"
#'   off, as in the package presets, width and height are what's drawn). Add
#'   others by their Cytoscape name, e.g. `"NODE_BORDER_PAINT"`.
#' @inheritParams mirror_layout
#'
#' @return A data frame of what was changed, invisibly: `node`,
#'   `copied_from`, `property`, `action` (`"set"` the twin's value, or
#'   `"clear"` an edit because it was removed from the twin), `value`,
#'   `reason`.
#'
#' @seealso [mirror_cytoscape_edge_bends()] for edge bends,
#'   [mirror_cytoscape_layout()] for positions, [copy_cytoscape_layout()] to
#'   copy the result to other networks.
#'
#' @examples
#' \dontrun{
#' # after recolouring or resizing some nodes in Cytoscape:
#' mirror_cytoscape_node_styles("m-f_circuit")
#' }
#'
#' @export
mirror_cytoscape_node_styles <- function(network = NULL,
                                         properties = c("NODE_FILL_COLOR", "NODE_WIDTH",
                                                        "NODE_HEIGHT", "NODE_SIZE"),
                                         master = c("L", "R"), sep = "_") {

  master <- match.arg(master)
  if (!is.character(properties) || length(properties) == 0 || anyNA(properties)) {
    stop("`properties` must be a character vector of Cytoscape node visual property names.", call. = FALSE)
  }
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  nv <- .cy_net_view(network)
  pairs <- .node_twin_pairs(.cy_elements(nv$net)$nodes, master, sep)

  changes <- list()
  from_style <- character(0)
  for (prop in properties) {
    res <- .mirror_property(nv, "nodes", pairs, prop)
    if (nrow(res$todo)) changes[[prop]] <- cbind(res$todo, property = prop, stringsAsFactors = FALSE)
    if (length(res$from_style)) from_style <- c(from_style, paste0(res$from_style, " (", prop, ")"))
  }

  out <- if (length(changes)) do.call(rbind, changes) else
    data.frame(set_name = character(0), from_name = character(0), property = character(0),
               action = character(0), value = character(0), reason = character(0),
               stringsAsFactors = FALSE)
  out <- data.frame(node = out$set_name, copied_from = out$from_name, property = out$property,
                    action = out$action, value = out$value, reason = out$reason,
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL

  message(sum(out$action == "set"), " node edit(s) mirrored, ", sum(out$action == "clear"),
          " removed to match their twin.")
  if (length(from_style)) {
    message("Left alone, as the difference comes from the style rather than an edit: ",
            paste(utils::head(from_style, 10), collapse = ", "),
            if (length(from_style) > 10) paste0(", ... (", length(from_style), " in all)") else "")
  }

  invisible(out)
}
