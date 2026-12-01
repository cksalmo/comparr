#' Mirror hand-made edge bends onto each edge's twin
#'
#' The edge counterpart of [mirror_cytoscape_layout()]. Bend edges by hand in
#' the Cytoscape GUI, then run this to give each edge's mirror twin the
#' mirror-image bend. The twin of `A_L -> B_L` is `A_R -> B_R`; edges that
#' cross the midline swap both ends (`A_L -> B_R` mirrors to `A_R -> B_L`);
#' edges with a midline end swap only their lateral end. Edges between two
#' midline nodes are their own mirror image, and edges whose twin isn't in the
#' network (a connection present on one side only) have nothing to mirror
#' onto; both are left exactly as they are.
#'
#' Cytoscape stores each bend handle relative to its edge (the angle away from
#' the source-to-target line, and the distance along it), so a mirrored bend
#' stays correct wherever the nodes are, as long as the layout itself is
#' mirrored. Run [mirror_cytoscape_layout()] as well.
#'
#' @section Which edge of a pair is copied:
#' Each run saves every paired edge's bend in a column of the network's edge
#' table, `mirror_last_EDGE_BEND`. The next run compares each edge with that
#' saved bend, so it knows which edges you've changed since:
#' * if you changed one edge of a pair, it's mirrored onto the other,
#'   whichever side it's on, so you can bend whichever edge is easier to
#'   reach, as often as you like;
#' * if you changed both, the master edge wins: the one whose source is on
#'   the `master` side (or, for an edge from a midline node, whose target
#'   is);
#' * removing a bend counts as a change: if you straighten one edge of a
#'   pair, its twin's bend is removed too.
#'
#' The first run on a network has nothing saved to compare with. It falls
#' back to copying whichever edge of a pair has been bent by hand (has a
#' bypass), with the master edge winning if both have. The same happens if
#' the `mirror_last_EDGE_BEND` column is deleted, which is how to make the
#' function forget its saved state. The column is per network, so it doesn't
#' come along with [copy_cytoscape_layout()].
#'
#' Pairs that differ only because of the style (no hand edits) are left
#' alone and listed in a message. Bends are set as bypasses, which are kept
#' when a style is re-applied.
#'
#' Requires the RCy3 package and a running Cytoscape session.
#'
#' @param network Network name or SUID. Default `NULL`, the current network.
#' @inheritParams mirror_layout
#'
#' @return A data frame of what was changed, invisibly: `edge`,
#'   `copied_from`, `action` (`"set"` a mirrored bend, or `"clear"` a bend
#'   because it was removed from the twin), `bend`, `reason`. Bent edges
#'   with no twin in the network are listed in a message.
#'
#' @seealso [mirror_cytoscape_node_styles()] for node colour and size,
#'   [mirror_cytoscape_layout()] for positions, [copy_cytoscape_layout()] to
#'   copy the result to other networks.
#'
#' @examples
#' \dontrun{
#' # after bending some edges in Cytoscape:
#' mirror_cytoscape_layout("m-f_circuit")
#' mirror_cytoscape_edge_bends("m-f_circuit")
#' }
#'
#' @export
mirror_cytoscape_edge_bends <- function(network = NULL, master = c("L", "R"), sep = "_") {

  master <- match.arg(master)
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  nv <- .cy_net_view(network)
  edges <- .cy_elements(nv$net)$edges
  tw <- .edge_twin_pairs(edges, master, sep)

  res <- .mirror_property(nv, "edges", tw$pairs, "EDGE_BEND", transform = .mirror_bend, same = .same_bend)
  todo <- res$todo
  out <- data.frame(edge = todo$set_name, copied_from = todo$from_name, action = todo$action,
                    bend = todo$value, reason = todo$reason, stringsAsFactors = FALSE)

  message(sum(out$action == "set"), " edge bend(s) mirrored, ", sum(out$action == "clear"),
          " removed to match a straightened twin.")
  if (length(res$bad)) {
    warning("Skipped ", length(res$bad), " edge pair(s) whose bend isn't in the expected ",
            "\"cos,sin,ratio|...\" format: ", paste(utils::head(res$bad, 5), collapse = ", "),
            call. = FALSE)
  }
  bends <- .cy_rendered(nv, "edges", "EDGE_BEND")
  lone <- tw$no_twin[nzchar(bends[tw$no_twin])]
  if (length(lone)) {
    i <- match(lone, edges$suid)
    message("Bent edges with no twin in this network, left as they are: ",
            paste(paste0(edges$source[i], " -> ", edges$target[i]), collapse = ", "))
  }
  if (length(tw$duplicated)) {
    message("Skipped ", length(tw$duplicated), " edge(s) that share their source, ",
            "target and interaction with another edge, so their twin is ambiguous.")
  }
  if (length(res$from_style)) {
    message("Left alone, as the difference comes from the style rather than an edit: ",
            paste(utils::head(res$from_style, 10), collapse = ", "))
  }

  invisible(out)
}
