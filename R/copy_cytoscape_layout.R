#' Copy node positions, edge bends and node styling between Cytoscape networks
#'
#' Hand-tune one network in Cytoscape, then copy the result to others that
#' share its nodes, e.g. from the M-F comparison graph to the separate male
#' and female graphs. Nodes are matched by name; edges by source name, target
#' name and interaction type.
#'
#' * **Positions** (`positions = TRUE`): each target node is moved to where
#'   the same node is in `from`, and the position is also written to the
#'   target's `x_coord`/`y_coord` columns, so re-applying a style that maps
#'   position from those columns (as the package presets do with
#'   [apply_coordinate_mapping()]) keeps it. The same is done for `from`
#'   itself: its current on-screen positions, including any nodes dragged by
#'   hand, are saved to its own `x_coord`/`y_coord`, so re-applying its style
#'   doesn't move it back to an older layout.
#' * **Bends** (`bends = TRUE`): a true copy. Every edge the target shares
#'   with `from` ends up bent exactly as in `from`, including being straight:
#'   a target edge that's bent where the `from` edge is straight has its bend
#'   removed, but only if you say so: when there are any such edges and
#'   `remove_bends` isn't given, the function stops before changing
#'   anything, lists them, and explains the choice (see `remove_bends`), or,
#'   with `ask = TRUE`, asks you.
#'   Bends are stored relative to their edge, so copy positions too, or they
#'   won't land in the same place.
#' * **Node styling** (`node_styles = TRUE`, off by default): node colour and
#'   size that were *edited by hand* in `from` (bypasses) are copied onto the
#'   same nodes in each target. Values that come from the style are not
#'   copied, because they can legitimately differ between networks (e.g. fill
#'   colour by dimorphism). Edits already in a target are kept, except where
#'   `from` has its own edit for that node.
#'
#' Nodes and edges that are only in a target are left alone; counts are given
#' in the returned summary. Copying adds bypasses to the targets; these are
#' kept when a style is re-applied.
#'
#' Unlike [get_cytoscape_layout()], this reads `from` directly, so it doesn't
#' matter which network is selected in Cytoscape.
#'
#' Requires the RCy3 package and a running Cytoscape session.
#'
#' @param from Network name or SUID to copy from.
#' @param to Names or SUIDs of one or more networks to copy to.
#' @param positions Copy node positions? Default `TRUE`.
#' @param bends Copy edge bends? Default `TRUE`.
#' @param node_styles Copy hand-edited node colour and size? Default `FALSE`.
#' @param node_properties Node visual properties copied when `node_styles =
#'   TRUE`. Default fill colour, width, height and size.
#' @param remove_bends What to do when a target edge is bent but the same edge
#'   in `from` is straight:
#'   * `TRUE`: straighten them, so the targets match `from` exactly. Use this
#'     when `from` is the one network you tune and the others should copy it.
#'   * `FALSE`: keep them, and copy everything else. Use this when you bent
#'     some edges in a target on purpose and want to keep them.
#'   * `NULL` (default): if there are any such edges, stop without changing
#'     anything, list them, and explain how to choose `TRUE` or `FALSE`; or,
#'     with `ask = TRUE`, ask.
#' @param ask If `TRUE`, and `remove_bends` isn't given, list the edges and
#'   ask at the console whether to straighten them, instead of stopping.
#'   Default `FALSE`. The question only works if nothing else is waiting to
#'   run: if you run several lines or blocks at once, R reads the next line
#'   of code as the answer. Run the call on its own (e.g. the cursor inside
#'   its block and Cmd/Ctrl+Enter). If no usable answer comes, or R isn't
#'   running interactively, it stops with the same explanation as
#'   `ask = FALSE`, without changing anything.
#'
#' @return A data frame with one row per target network: `network`,
#'   `nodes_moved`, `nodes_not_in_from`, `bends_copied`, `bends_removed`,
#'   `bends_kept` (bent target edges kept with `remove_bends = FALSE`),
#'   `edges_not_in_from`, `node_styles_copied`. Invisibly.
#'
#' @seealso [mirror_cytoscape_layout()], [mirror_cytoscape_edge_bends()],
#'   [mirror_cytoscape_node_styles()] to make the `from` network symmetric
#'   first.
#'
#' @examples
#' \dontrun{
#' copy_cytoscape_layout(from = "power_amal_M-F_input",
#'                       to = c("power_amal_F_input", "power_amal_M_input"))
#' }
#'
#' @export
copy_cytoscape_layout <- function(from, to, positions = TRUE, bends = TRUE, node_styles = FALSE,
                                  node_properties = c("NODE_FILL_COLOR", "NODE_WIDTH",
                                                      "NODE_HEIGHT", "NODE_SIZE"),
                                  remove_bends = NULL, ask = FALSE) {

  flag <- function(x, nm) {
    if (!is.logical(x) || length(x) != 1 || is.na(x)) stop("`", nm, "` must be TRUE or FALSE.", call. = FALSE)
  }
  flag(positions, "positions"); flag(bends, "bends"); flag(node_styles, "node_styles")
  if (!is.null(remove_bends)) flag(remove_bends, "remove_bends")
  flag(ask, "ask")
  if (!positions && !bends && !node_styles) {
    stop("Nothing to copy: `positions`, `bends` and `node_styles` are all FALSE.", call. = FALSE)
  }
  if (missing(from) || length(from) != 1 || is.na(from)) stop("`from` must be one network name or SUID.", call. = FALSE)
  if (missing(to) || length(to) == 0 || anyNA(to)) stop("`to` must name one or more networks.", call. = FALSE)
  if (node_styles && (!is.character(node_properties) || length(node_properties) == 0 || anyNA(node_properties))) {
    stop("`node_properties` must be a character vector of Cytoscape node visual property names.", call. = FALSE)
  }
  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  # ---- read the source ----
  src_nv <- .cy_net_view(from)
  targets <- lapply(to, .cy_net_view)
  target_names <- vapply(targets, function(t) RCy3::getNetworkName(t$net), character(1))
  if (src_nv$net %in% vapply(targets, function(t) t$net, numeric(1))) {
    stop("`to` includes the `from` network.", call. = FALSE)
  }
  src <- .cy_elements(src_nv$net)
  if (positions) {
    src_x <- .cy_rendered(src_nv, "nodes", "NODE_X_LOCATION")
    src_y <- .cy_rendered(src_nv, "nodes", "NODE_Y_LOCATION")
  }
  if (bends) src$edges$bend <- unname(.cy_rendered(src_nv, "edges", "EDGE_BEND")[src$edges$suid])
  src_styles <- list()
  if (node_styles) {
    for (prop in node_properties) {
      vals <- .cy_rendered(src_nv, "nodes", prop)
      edited <- vapply(src$nodes$suid, function(s) .cy_has_bypass(src_nv, "nodes", s, prop), logical(1))
      src_styles[[prop]] <- stats::setNames(unname(vals[src$nodes$suid[edited]]), src$nodes$name[edited])
    }
  }

  # ---- plan every target before changing anything ----
  plans <- lapply(targets, function(nv) {
    tgt <- .cy_elements(nv$net)
    plan <- list(nv = nv, nodes = tgt$nodes)
    plan$matched <- intersect(tgt$nodes$name, src$nodes$name)
    if (bends) {
      tgt$edges$bend <- unname(.cy_rendered(nv, "edges", "EDGE_BEND")[tgt$edges$suid])
      plan$bends <- .plan_bend_copy(src$edges, tgt$edges)
    }
    if (node_styles) {
      plan$styles <- lapply(names(src_styles), function(prop) {
        v <- src_styles[[prop]]
        v <- v[names(v) %in% tgt$nodes$name]
        if (length(v) == 0) return(NULL)
        cur <- .cy_rendered(nv, "nodes", prop)[tgt$nodes$suid[match(names(v), tgt$nodes$name)]]
        keep <- !.same_value(v, cur)
        if (!any(keep)) return(NULL)
        data.frame(suid = names(cur)[keep], value = unname(v[keep]), prop = prop, stringsAsFactors = FALSE)
      })
    }
    plan
  })

  # ---- bends bent in a target but straight in the source: the user decides ----
  n_remove <- if (bends) vapply(plans, function(p) nrow(p$bends$remove), integer(1)) else 0L
  do_remove <- isTRUE(remove_bends)
  if (sum(n_remove) > 0 && is.null(remove_bends)) {
    src_name <- RCy3::getNetworkName(src_nv$net)
    lines <- unlist(lapply(seq_along(plans), function(i) {
      r <- plans[[i]]$bends$remove
      if (nrow(r) == 0) return(NULL)
      paste0("  ", target_names[i], ": ",
             paste(utils::head(r$name, 8), collapse = ", "),
             if (nrow(r) > 8) paste0(", ... (", nrow(r), " in all)") else "")
    }))
    listing <- paste0(sum(n_remove), " edge(s) are bent in the target network(s) but straight in '",
                      src_name, "':\n", paste(lines, collapse = "\n"), "\n")

    answer <- NA
    no_answer <- ""
    if (ask && .can_ask()) {
      cat(listing)
      answer <- tryCatch(.ask_yes_no("Straighten these bends?"), error = function(e) NA)
      if (is.na(answer)) {
        no_answer <- paste0("No usable answer, so nothing was done. If you ran several lines at ",
                            "once, the next line of code was read as the answer: run this call ",
                            "on its own to answer.\n\n")
      }
    }
    if (is.na(answer)) {
      stop(listing, "\n", no_answer,
           "Nothing was changed. Choose what to do with these bends and run again:\n",
           "  remove_bends = TRUE:  straighten them, so the targets match '", src_name, "' exactly.\n",
           "                        Use this when that's the one network you tune and the others should copy it.\n",
           "  remove_bends = FALSE: keep them, and copy everything else.\n",
           "                        Use this when you bent these edges in a target on purpose.",
           if (!ask) paste0("\n* OR * turn on the live user input option with ask = TRUE. That requires the ",
                            "copy_cytoscape_layout() call be run manually by itself."),
           call. = FALSE)
    }
    do_remove <- answer
  }

  # ---- write ----
  # Save the source's positions to its own x_coord/y_coord first. Nodes
  # dragged by hand are moved only on screen; without this, re-applying the
  # source's style (which maps position from those columns) would snap it
  # back to its old layout, even though the targets keep the copied one.
  if (positions && nrow(src$nodes)) {
    RCy3::loadTableData(data.frame(name = src$nodes$name,
                                   x_coord = as.numeric(src_x[src$nodes$suid]),
                                   y_coord = as.numeric(src_y[src$nodes$suid]),
                                   stringsAsFactors = FALSE),
                        data.key.column = "name", table = "node", table.key.column = "name",
                        network = src_nv$net)
  }

  summary <- lapply(seq_along(plans), function(i) {
    p <- plans[[i]]
    nv <- p$nv
    nodes_moved <- 0L
    if (positions && length(p$matched)) {
      src_suid <- src$nodes$suid[match(p$matched, src$nodes$name)]
      tgt_suid <- p$nodes$suid[match(p$matched, p$nodes$name)]
      x <- as.numeric(src_x[src_suid])
      y <- as.numeric(src_y[src_suid])
      RCy3::loadTableData(data.frame(name = p$matched, x_coord = x, y_coord = y, stringsAsFactors = FALSE),
                          data.key.column = "name", table = "node", table.key.column = "name",
                          network = nv$net)
      .cy_set_bypass(nv, "nodes", tgt_suid, as.character(x), "NODE_X_LOCATION", bypass = FALSE)
      .cy_set_bypass(nv, "nodes", tgt_suid, as.character(y), "NODE_Y_LOCATION", bypass = FALSE)
      nodes_moved <- length(p$matched)
    }
    b <- if (bends) p$bends else list(copy = data.frame(suid = character(0)),
                                      remove = data.frame(suid = character(0)), unmatched = NA_integer_)
    if (bends) {
      .cy_set_bypass(nv, "edges", b$copy$suid, b$copy$value, "EDGE_BEND")
      if (do_remove) .cy_clear_bypass(nv, "edges", b$remove$suid, "EDGE_BEND")
    }
    n_styles <- 0L
    if (node_styles) {
      for (s in Filter(Negate(is.null), p$styles)) {
        .cy_set_bypass(nv, "nodes", s$suid, s$value, s$prop[1])
        n_styles <- n_styles + nrow(s)
      }
    }
    data.frame(network = target_names[i],
               nodes_moved = nodes_moved,
               nodes_not_in_from = if (positions || node_styles) nrow(p$nodes) - length(p$matched) else NA_integer_,
               bends_copied = if (bends) nrow(b$copy) else NA_integer_,
               bends_removed = if (bends) if (do_remove) nrow(b$remove) else 0L else NA_integer_,
               bends_kept = if (bends) if (do_remove) 0L else nrow(b$remove) else NA_integer_,
               edges_not_in_from = b$unmatched,
               node_styles_copied = if (node_styles) n_styles else NA_integer_,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, summary)
  print(out, row.names = FALSE)
  invisible(out)
}
