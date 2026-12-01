#' Subtract one connectivity graph from another, edge by edge
#'
#' Compares two graphs over the same kind of nodes (e.g. one per sex or
#' dataset) and returns one graph holding every edge from either, with both
#' graphs' weights side by side and their difference (`graph_1` minus
#' `graph_2`). An edge missing from one graph counts as 0 there.
#'
#' Edges are matched on `from`, `to` and, when both graphs have an edge `nt`
#' attribute, `nt` too. That keeps parallel edges apart, e.g. the separate
#' GABA and acetylcholine edges [amalgamate_nodes()] creates with
#' `allow_parallel_nt_edges = TRUE`, so a GABA edge is only ever compared with
#' a GABA edge. `igraph::union()` matches on `from`/`to` alone and can pair
#' such edges up arbitrarily, which is why this doesn't use it. If either
#' graph has duplicate edges that these columns can't tell apart, this stops
#' with an error rather than guess which ones to pair.
#'
#' Vertex attributes from both graphs are kept (e.g. `super_class`,
#' `dimorphism`, `layer`), taking `graph_1`'s value where it has one and
#' `graph_2`'s otherwise. Vertex `nt` is combined instead, since the two
#' datasets can genuinely disagree: one shared value stays as is, differing
#' values become `"mixed (...)"` (also merging any existing `"mixed (...)"`
#' labels), and no informative value gives `"unknown"`. Only vertices with at
#' least one edge are kept.
#'
#' @param graph_1,graph_2 igraph objects to compare. The result is
#'   `graph_1` minus `graph_2`.
#' @param weight_cols Edge attributes to compare. Each must exist in both
#'   graphs. Default `c("percent_input", "percent_output")`.
#' @param labels Two suffixes marking which graph a column came from.
#'   Default `c("1", "2")`.
#'
#' @return An igraph object. For each weight column, e.g. `percent_input`, its
#'   edges have `percent_input_<label 1>`, `percent_input_<label 2>`,
#'   `difference_input` (graph 1 minus graph 2) and `abs_difference_input`.
#'   A leading `percent_` is dropped from the difference names; other columns
#'   keep their full name, e.g. `difference_weight`. Any other edge
#'   attributes (e.g. `synapses`) are kept from both graphs with the same
#'   suffixes.
#'
#' @examples
#' g_m <- igraph::graph_from_data_frame(data.frame(
#'   from = c("A", "B"), to = c("C", "C"), nt = c("gaba", "acetylcholine"),
#'   percent_input = c(60, 40), percent_output = c(10, 5)))
#' g_f <- igraph::graph_from_data_frame(data.frame(
#'   from = "A", to = "C", nt = "gaba",
#'   percent_input = 100, percent_output = 12))
#' g_diff <- subtract_graphs(g_m, g_f, labels = c("m", "f"))
#' igraph::as_data_frame(g_diff, what = "edges")
#'
#' @export
subtract_graphs <- function(graph_1, graph_2,
                            weight_cols = c("percent_input", "percent_output"),
                            labels = c("1", "2")) {

  if (!igraph::is_igraph(graph_1) || !igraph::is_igraph(graph_2)) {
    stop("graph_1 and graph_2 must both be igraph objects")
  }
  if (length(labels) != 2 || labels[1] == labels[2]) {
    stop("labels must be two different suffixes, e.g. c(\"1\", \"2\")")
  }

  graphs <- list(graph_1, graph_2)

  for (i in 1:2) {
    missing_cols <- setdiff(weight_cols, igraph::edge_attr_names(graphs[[i]]))
    if (length(missing_cols) > 0) {
      stop("graph_", i, " has no edge attribute(s): ", paste(missing_cols, collapse = ", "))
    }
  }

  # Match on nt too when both graphs have it, so parallel per-NT edges are
  # only ever compared like with like
  match_by <- c("from", "to")
  if (all(vapply(graphs, function(g) "nt" %in% igraph::edge_attr_names(g), logical(1)))) {
    match_by <- c(match_by, "nt")
  }

  edges <- lapply(1:2, function(i) {
    e <- igraph::as_data_frame(graphs[[i]], what = "edges")
    if (anyDuplicated(e[match_by])) {
      stop("graph_", i, " has duplicate edges with the same ",
           paste(match_by, collapse = "/"),
           ", so they can't be matched to graph_", 3 - i, " reliably.",
           if (!"nt" %in% match_by) " Add an edge nt attribute to both graphs to tell them apart." else "")
    }
    other_cols <- setdiff(names(e), match_by)
    names(e)[match(other_cols, names(e))] <- paste0(other_cols, "_", labels[i])
    e
  })

  edges_joined <- dplyr::full_join(edges[[1]], edges[[2]], by = match_by)

  for (col in weight_cols) {
    col_1 <- paste0(col, "_", labels[1])
    col_2 <- paste0(col, "_", labels[2])
    edges_joined[[col_1]][is.na(edges_joined[[col_1]])] <- 0
    edges_joined[[col_2]][is.na(edges_joined[[col_2]])] <- 0

    stem <- sub("^percent_", "", col)
    edges_joined[[paste0("difference_", stem)]] <- edges_joined[[col_1]] - edges_joined[[col_2]]
    edges_joined[[paste0("abs_difference_", stem)]] <- abs(edges_joined[[paste0("difference_", stem)]])
  }

  g <- igraph::graph_from_data_frame(edges_joined, directed = igraph::is_directed(graph_1))

  # Rebuilding from edges drops vertex attributes, so carry them back over
  vertices <- lapply(graphs, igraph::as_data_frame, what = "vertices")
  node_names <- igraph::V(g)$name

  attr_from <- function(i, attr) {
    v <- vertices[[i]]
    if (!attr %in% names(v)) return(rep(NA, length(node_names)))
    v[[attr]][match(node_names, v$name)]
  }

  other_attrs <- setdiff(union(names(vertices[[1]]), names(vertices[[2]])), c("name", "nt"))
  for (attr in other_attrs) {
    value <- attr_from(1, attr)
    fill <- is.na(value)
    value[fill] <- attr_from(2, attr)[fill]
    g <- igraph::set_vertex_attr(g, attr, value = value)
  }

  # nt: combine both graphs' values rather than pick one
  if (any(vapply(vertices, function(v) "nt" %in% names(v), logical(1)))) {
    nt_tokens <- function(x) {
      if (is.na(x) || x %in% c("", "unknown")) return(character(0))
      if (grepl("^mixed \\(", x)) {
        return(unlist(strsplit(sub("^mixed \\((.*)\\)$", "\\1", x), ", ")))
      }
      x
    }
    merge_nt <- function(nt_1, nt_2) {
      tokens <- unique(c(nt_tokens(nt_1), nt_tokens(nt_2)))
      if (length(tokens) == 0) return("unknown")
      if (length(tokens) == 1) return(tokens)
      paste0("mixed (", paste(sort(tokens), collapse = ", "), ")")
    }
    nt_1 <- as.character(attr_from(1, "nt"))
    nt_2 <- as.character(attr_from(2, "nt"))
    igraph::V(g)$nt <- unname(mapply(merge_nt, nt_1, nt_2))
  }

  g
}
