#' Set node positions from a layout table
#'
#' Copies `x`/`y` from a layout table onto a graph's `x_coord`/`y_coord`
#' vertex attributes, matching by node name. Those attributes become node
#' positions in Cytoscape through the `x_coord`/`y_coord` mapping (see
#' [apply_coordinate_mapping()]; the package's shared styles already have it).
#'
#' Because it matches by name, one table can position several graphs the same
#' way, e.g. the male, female and [subtract_graphs()] versions of a circuit.
#'
#' @param g An igraph object.
#' @param layout A data frame with columns `name`, `x`, `y`, e.g. from
#'   [layout_symmetric()], [mirror_layout()] or [get_cytoscape_layout()].
#'
#' @return `g` with `x_coord` and `y_coord` vertex attributes. Nodes missing
#'   from `layout` get `NA`, with a warning naming them.
#'
#' @examples
#' g <- igraph::graph_from_data_frame(data.frame(from = "DNa_L", to = "DNa_R"))
#' lay <- data.frame(name = c("DNa_L", "DNa_R"), x = c(-100, 100), y = c(0, 0))
#' igraph::V(apply_layout_table(g, lay))$x_coord
#'
#' @export
apply_layout_table <- function(g, layout) {

  if (!igraph::is_igraph(g)) stop("`g` must be an igraph object.", call. = FALSE)
  if (!is.data.frame(layout) || !all(c("name", "x", "y") %in% names(layout))) {
    stop("`layout` must be a data frame with columns name, x, y.", call. = FALSE)
  }
  if (anyDuplicated(layout$name)) {
    stop("`layout` has duplicate node names.", call. = FALSE)
  }

  node_names <- igraph::V(g)$name
  i <- match(node_names, as.character(layout$name))

  missing <- node_names[is.na(i)]
  if (length(missing) > 0) {
    warning(length(missing), " node(s) have no position in `layout` (x_coord/y_coord left NA): ",
            paste(utils::head(missing, 10), collapse = ", "),
            if (length(missing) > 10) ", ..." else "", call. = FALSE)
  }

  igraph::V(g)$x_coord <- as.numeric(layout$x[i])
  igraph::V(g)$y_coord <- as.numeric(layout$y[i])
  g
}
