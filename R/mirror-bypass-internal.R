# Helpers shared by mirror_cytoscape_node_styles(), mirror_cytoscape_edge_bends()
# and copy_cytoscape_layout()
#
# The two mirror functions work the same way (see .mirror_property()): pair
# each master-side object with its mirror twin, compare their rendered values
# of a visual property, and where they differ copy the one that changed since
# the last run (recorded in a `mirror_last_<property>` table column) across
# as a bypass. Cytoscape only reports rendered values in bulk, so bypasses are
# checked one object at a time, and only for pairs that differ.
#

#' Whether a yes/no question can be asked at the console (wrapped so tests
#' can stand in for it)
#' @noRd
.can_ask <- function() interactive()

#' Ask a yes/no question at the console: TRUE, FALSE, or NA (cancelled)
#' @noRd
.ask_yes_no <- function(question) utils::askYesNo(question, default = FALSE)

#' Network SUID and its first view SUID
#' @noRd
.cy_net_view <- function(network) {
  net <- RCy3::getNetworkSuid(network)
  views <- RCy3::getNetworkViews(network = net)
  if (length(views) == 0) {
    stop("Network ", net, " has no view, so it has no visual properties to mirror.", call. = FALSE)
  }
  list(net = net, view = views[[1]])
}

#' Node and edge tables (SUID, names, edge endpoints) in one call
#' @noRd
.cy_elements <- function(net) {
  j <- RCy3::cyrestGET(paste0("networks/", net))
  nodes <- j$elements$nodes
  edges <- j$elements$edges
  node_df <- data.frame(
    suid = vapply(nodes, function(n) as.character(n$data$SUID), character(1)),
    name = vapply(nodes, function(n) as.character(rlang::`%||%`(n$data$name, NA_character_)), character(1)),
    stringsAsFactors = FALSE
  )
  edge_df <- data.frame(
    suid = vapply(edges, function(e) as.character(e$data$SUID), character(1)),
    source = vapply(edges, function(e) as.character(e$data$source), character(1)),
    target = vapply(edges, function(e) as.character(e$data$target), character(1)),
    interaction = vapply(edges, function(e) as.character(rlang::`%||%`(e$data$interaction, "")), character(1)),
    stringsAsFactors = FALSE
  )
  edge_df$source <- node_df$name[match(edge_df$source, node_df$suid)]
  edge_df$target <- node_df$name[match(edge_df$target, node_df$suid)]
  list(nodes = node_df, edges = edge_df)
}

#' Rendered value of one visual property for every node or edge, by SUID
#' @noRd
.cy_rendered <- function(nv, kind, prop) {
  res <- RCy3::cyrestGET(paste("networks", nv$net, "views", nv$view, kind, sep = "/"),
                         list(visualProperty = prop))
  vals <- vapply(res, function(x) {
    v <- x$view[[1]][["value"]]
    if (is.null(v)) "" else as.character(v)
  }, character(1))
  stats::setNames(vals, vapply(res, function(x) as.character(x$SUID), character(1)))
}

#' Does this one node or edge have a bypass for `prop`?
#'
#' CyREST answers 404 when there's none, which RCy3::cyrestGET() turns into an
#' error, so any error here means "no bypass". Callers read rendered values
#' first, so an unreachable Cytoscape has already failed loudly by then.
#' @noRd
.cy_has_bypass <- function(nv, kind, suid, prop) {
  tryCatch({
    res <- RCy3::cyrestGET(paste("networks", nv$net, "views", nv$view, kind, suid, prop, "bypass", sep = "/"))
    !is.null(res$data) && length(res$data) > 0
  }, error = function(e) FALSE)
}

#' Set bypasses for several nodes or edges in one call
#' @noRd
.cy_set_bypass <- function(nv, kind, suids, values, prop, bypass = TRUE) {
  if (length(suids) == 0) return(invisible(NULL))
  num <- suppressWarnings(as.numeric(values))
  body <- lapply(seq_along(suids), function(i) {
    v <- if (!is.na(num[i]) && !grepl(",", values[i], fixed = TRUE)) num[i] else values[i]
    list(SUID = as.numeric(suids[i]), view = list(list(visualProperty = prop, value = v)))
  })
  RCy3::cyrestPUT(paste("networks", nv$net, "views", nv$view, kind, sep = "/"),
                  parameters = list(bypass = bypass), body = body)
  invisible(NULL)
}

#' Remove a bypass from several nodes or edges (one call each)
#' @noRd
.cy_clear_bypass <- function(nv, kind, suids, prop) {
  for (s in suids) {
    tryCatch(RCy3::cyrestDELETE(paste("networks", nv$net, "views", nv$view, kind, s, prop, "bypass", sep = "/")),
             error = function(e) NULL)
  }
  invisible(NULL)
}

#' Same rendered value? Numbers compare numerically, anything else (colours)
#' ignoring case.
#' @noRd
.same_value <- function(x, y) {
  nx <- suppressWarnings(as.numeric(x))
  ny <- suppressWarnings(as.numeric(y))
  ifelse(!is.na(nx) & !is.na(ny), abs(nx - ny) < 1e-6, toupper(x) == toupper(y))
}

#' Parse an EDGE_BEND value into a matrix of handles (cos, sin, ratio)
#'
#' Cytoscape stores each handle as "cos,sin,ratio": the angle between the
#' source->target line and the source->handle line, and the handle's distance
#' from the source as a fraction of the edge length. Handles are separated by
#' "|". Returns a 0-row matrix for no bend, NULL if the value isn't in that
#' format.
#' @noRd
.parse_bend <- function(bend) {
  if (is.na(bend) || !nzchar(bend)) return(matrix(numeric(0), ncol = 3))
  handles <- strsplit(strsplit(bend, "|", fixed = TRUE)[[1]], ",", fixed = TRUE)
  if (!all(lengths(handles) == 3)) return(NULL)
  m <- suppressWarnings(matrix(as.numeric(unlist(handles)), ncol = 3, byrow = TRUE))
  if (anyNA(m)) return(NULL)
  m
}

#' Mirror image of an EDGE_BEND value
#'
#' Reflection keeps each handle's distance and the size of its angle but
#' reverses the angle's direction, so only sin changes sign. This holds
#' wherever the nodes are, because handles are stored relative to the edge.
#' NA if the value can't be parsed.
#' @noRd
.mirror_bend <- function(bend) {
  m <- .parse_bend(bend)
  if (is.null(m)) return(NA_character_)
  if (nrow(m) == 0) return("")
  m[, 2] <- -m[, 2]
  m[m == 0] <- 0  # no "-0"
  paste(apply(m, 1, function(h) paste(sprintf("%.15g", h), collapse = ",")), collapse = "|")
}

#' Same bend? Compared numerically, handle by handle.
#' @noRd
.same_bend <- function(x, y) {
  mapply(function(a, b) {
    ma <- .parse_bend(a)
    mb <- .parse_bend(b)
    !is.null(ma) && !is.null(mb) && identical(dim(ma), dim(mb)) && all(abs(ma - mb) < 1e-6)
  }, x, y, USE.NAMES = FALSE)
}

#' Twin pairs of nodes: master-side node `a`, its twin `b` (SUIDs)
#' @noRd
.node_twin_pairs <- function(nodes, master, sep) {
  side <- .node_side(nodes$name, sep)
  m <- which(side == master)
  tw <- match(.twin_name(nodes$name[m], sep), nodes$name)
  ok <- !is.na(tw)
  data.frame(a = nodes$suid[m[ok]], b = nodes$suid[tw[ok]],
             a_name = nodes$name[m[ok]], b_name = nodes$name[tw[ok]],
             stringsAsFactors = FALSE)
}

#' Twin pairs of edges: master edge `a`, its mirror `b` (SUIDs)
#'
#' The twin of `A -> B` is `twin(A) -> twin(B)`, with the same interaction
#' type; midline nodes are their own twin. Edges between two midline nodes are
#' their own mirror and are left out. The master edge of a pair is the one
#' whose source is on the master side (or, for edges from a midline node,
#' whose target is). Also returns edges that have no twin, and edges skipped
#' because their source/target/interaction isn't unique.
#' @noRd
.edge_twin_pairs <- function(edges, master, sep) {
  mirror_end <- function(x) ifelse(.node_side(x, sep) == "M", x, .twin_name(x, sep))
  key <- paste(edges$source, edges$target, edges$interaction, sep = "\r")
  twin_key <- paste(mirror_end(edges$source), mirror_end(edges$target), edges$interaction, sep = "\r")
  dup <- key %in% key[duplicated(key)]
  self <- key == twin_key
  s_side <- .node_side(edges$source, sep)
  t_side <- .node_side(edges$target, sep)
  is_master <- s_side == master | (s_side == "M" & t_side == master)

  tw <- match(twin_key, key)
  tw[dup | dup[tw] %in% TRUE] <- NA
  use <- which(is_master & !self & !dup & !is.na(tw))
  name <- function(i) if (length(i)) paste0(edges$source[i], " -> ", edges$target[i]) else character(0)

  list(
    pairs = data.frame(a = edges$suid[use], b = edges$suid[tw[use]],
                       a_name = name(use), b_name = name(tw[use]),
                       stringsAsFactors = FALSE),
    no_twin = edges$suid[!self & !dup & is.na(tw)],
    duplicated = edges$suid[dup]
  )
}

#' Name of the table column that records a property's value after the last
#' mirroring run
#' @noRd
.record_col <- function(prop) paste0("mirror_last_", prop)

#' Records are stored as text; "" (e.g. a straight edge) is stored as
#' "<none>" so it can't be confused with a missing record.
#' @noRd
.enc_record <- function(x) ifelse(is.na(x) | !nzchar(x), "<none>", x)
.dec_record <- function(x) ifelse(!is.na(x) & x == "<none>", "", x)

#' Recorded values for `prop`, named by SUID; NA where there's no record
#' (including when the column doesn't exist yet)
#' @noRd
.cy_read_records <- function(nv, kind, prop) {
  tbl <- if (kind == "nodes") "defaultnode" else "defaultedge"
  base <- paste("networks", nv$net, "tables", tbl, "columns", sep = "/")
  none <- stats::setNames(character(0), character(0))
  cols <- vapply(RCy3::cyrestGET(base), function(cl) as.character(cl$name), character(1))
  if (!.record_col(prop) %in% cols) return(none)
  tryCatch({
    suids <- unlist(RCy3::cyrestGET(paste(base, "SUID", sep = "/"))$values)
    vals <- RCy3::cyrestGET(paste(base, .record_col(prop), sep = "/"))$values
    vals <- vapply(vals, function(v) if (is.null(v)) NA_character_ else as.character(v), character(1))
    stats::setNames(.dec_record(vals), as.character(suids))
  }, error = function(e) none)
}

#' Save the current values of `prop` for these SUIDs as the new record
#' @noRd
.cy_write_records <- function(nv, kind, prop, suids, values) {
  if (length(suids) == 0) return(invisible(NULL))
  df <- data.frame(SUID = as.numeric(suids), rec = .enc_record(values), stringsAsFactors = FALSE)
  names(df)[2] <- .record_col(prop)
  RCy3::loadTableData(df, data.key.column = "SUID", table = if (kind == "nodes") "node" else "edge",
                      table.key.column = "SUID", network = nv$net)
  invisible(NULL)
}

#' Decide what to copy for twin pairs whose values differ
#'
#' `va`/`vb`: current values; `ra`/`rb`: values recorded at the end of the
#' last run (NA if none); `has_a`/`has_b`: whether each side has a bypass.
#'
#' * With a record for both twins: the one that has changed since the last
#'   run is copied onto the other; if both have changed, the master side
#'   (`a`) wins.
#' * Otherwise (first run, or neither changed since the last run): the edited
#'   side (the one with a bypass) is copied; if both are edited, `a` wins; if
#'   neither is, the difference comes from the style and is left alone.
#'
#' The copied value is set as a bypass (through `transform`, which turns a
#' value into its mirror image) if the side it comes from has a bypass;
#' otherwise that side's edit has been removed, so the twin's bypass is
#' removed too (`action = "clear"`).
#' @noRd
.decide_copies <- function(pairs, va, vb, ra, rb, has_a, has_b,
                           transform = identity, same = .same_value) {
  recorded <- !is.na(ra) & !is.na(rb)
  ch_a <- recorded & !(same(va, ra) %in% TRUE)
  ch_b <- recorded & !(same(vb, rb) %in% TRUE)
  by_record <- ch_a | ch_b
  from_a <- ifelse(by_record, ch_a, has_a)
  from_b <- ifelse(by_record, !ch_a & ch_b, !has_a & has_b)
  reason <- ifelse(by_record,
                   ifelse(ch_a & ch_b, "both changed since last run: master side wins",
                          "changed since last run"),
                   ifelse(has_a & has_b, "both edited, no earlier run to compare with: master side wins",
                          "edited, no earlier run to compare with"))
  from_has <- c(has_a[from_a], has_b[from_b])
  value <- c(vapply(va[from_a], transform, character(1)), vapply(vb[from_b], transform, character(1)))
  out <- data.frame(
    set = c(pairs$b[from_a], pairs$a[from_b]),
    set_name = c(pairs$b_name[from_a], pairs$a_name[from_b]),
    from_name = c(pairs$a_name[from_a], pairs$b_name[from_b]),
    action = ifelse(from_has, "set", "clear"),
    value = ifelse(from_has, value, NA_character_),
    reason = c(reason[from_a], reason[from_b]),
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  attr(out, "left_alone") <- !from_a & !from_b
  out
}

#' Mirror one visual property across twin pairs, and update the record
#'
#' Shared by mirror_cytoscape_node_styles() and mirror_cytoscape_edge_bends().
#' Returns list(todo = what was done, from_style = names of pairs left alone,
#' bad = pairs skipped because a value couldn't be mirrored).
#' @noRd
.mirror_property <- function(nv, kind, pairs, prop, transform = identity, same = .same_value) {
  vals <- .cy_rendered(nv, kind, prop)
  rec <- .cy_read_records(nv, kind, prop)
  va <- unname(vals[pairs$a])
  vb <- unname(vals[pairs$b])
  ra <- unname(rec[pairs$a])
  rb <- unname(rec[pairs$b])

  ta <- vapply(va, transform, character(1), USE.NAMES = FALSE)
  bad <- is.na(ta) | is.na(vapply(vb, transform, character(1), USE.NAMES = FALSE))
  differ <- which(!bad & !(same(ta, vb) %in% TRUE))

  todo <- .decide_copies(pairs[0, ], character(0), character(0), character(0), character(0),
                         logical(0), logical(0), transform, same)
  from_style <- character(0)
  if (length(differ)) {
    p <- pairs[differ, , drop = FALSE]
    has_a <- vapply(p$a, function(s) .cy_has_bypass(nv, kind, s, prop), logical(1))
    has_b <- vapply(p$b, function(s) .cy_has_bypass(nv, kind, s, prop), logical(1))
    todo <- .decide_copies(p, va[differ], vb[differ], ra[differ], rb[differ], has_a, has_b, transform, same)
    sets <- todo$action == "set"
    .cy_set_bypass(nv, kind, todo$set[sets], todo$value[sets], prop)
    .cy_clear_bypass(nv, kind, todo$set[!sets], prop)
    alone <- attr(todo, "left_alone")
    if (any(alone)) from_style <- paste0(p$a_name[alone], " / ", p$b_name[alone])
  }

  # Record what every paired object looks like now, for the next run
  ids <- c(pairs$a, pairs$b)
  now <- if (nrow(todo)) .cy_rendered(nv, kind, prop) else vals
  .cy_write_records(nv, kind, prop, ids, unname(now[ids]))

  list(todo = todo, from_style = from_style, bad = pairs$a_name[bad])
}

#' Which target bends to set and which to remove, for a true copy
#'
#' `src`/`tgt`: data frames with `suid`, `source`, `target`, `interaction`,
#' `bend`. Edges are matched by source, target and interaction; any key
#' shared by two edges in either network is ambiguous and skipped.
#' @noRd
.plan_bend_copy <- function(src, tgt) {
  key <- function(e) paste(e$source, e$target, e$interaction, sep = "\r")
  ks <- key(src)
  kt <- key(tgt)
  ks[ks %in% ks[duplicated(ks)]] <- NA
  kt_ok <- !(kt %in% kt[duplicated(kt)])
  m <- match(kt, ks)
  m[!kt_ok] <- NA
  has <- !is.na(m)
  sb <- src$bend[m[has]]
  tb <- tgt$bend[has]
  sb[is.na(sb)] <- ""
  tb[is.na(tb)] <- ""
  differ <- !.same_bend(sb, tb)
  suid <- tgt$suid[has]
  name <- if (any(has)) paste0(tgt$source[has], " -> ", tgt$target[has]) else character(0)
  list(
    copy = data.frame(suid = suid[differ & nzchar(sb)], value = sb[differ & nzchar(sb)],
                      name = name[differ & nzchar(sb)], stringsAsFactors = FALSE),
    remove = data.frame(suid = suid[differ & !nzchar(sb)], name = name[differ & !nzchar(sb)],
                        stringsAsFactors = FALSE),
    unmatched = sum(!has)
  )
}
