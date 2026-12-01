#' Build cell-type edges split by side (left/right)
#'
#' Turns a neuron-to-neuron edge list into cell-type edges where each cell
#' type is split into a left and a right node, named `<cell_type>_L` and
#' `<cell_type>_R` (e.g. `DNp13_L`). Cell types listed in `midline` are not
#' split and keep their plain name. The result has the same `from`/`to`/
#' `synapses` shape as an ordinary type-to-type edge list, so it can be used
#' anywhere one is, e.g. [igraph::graph_from_data_frame()] or as
#' `full_edges` in [amalgamate_nodes()].
#'
#' Each neuron's cell type and side come from `neurons`, not from any
#' cell-type columns already in `neuron_edges`. Side values `"left"`/`"L"`
#' and `"right"`/`"R"` are recognised (any case). Edges are not filtered, so
#' remove autapses (`pre == post`) beforehand if you don't want them.
#'
#' Cell types whose cells all sit on one side are reported in a message, and
#' returned in the `"one_sided_types"` attribute of the result. Some are real
#' asymmetries or annotation gaps; unpaired midline types belong in
#' `midline` instead.
#'
#' @param neuron_edges Data frame of neuron-level edges.
#' @param neurons Data frame with one row per neuron: ID, cell type and side.
#' @param midline Optional data frame with a `cell_type` column listing
#'   unpaired midline cell types. If `NULL`, a warning is given and every
#'   cell type is split.
#' @param pre_col,post_col Columns of `neuron_edges` holding the pre- and
#'   post-synaptic neuron IDs. Default `"pre"`, `"post"`.
#' @param weight_col Column of `neuron_edges` holding synapse counts.
#'   Default `"count"`.
#' @param id_col,type_col,side_col Columns of `neurons` holding the neuron
#'   ID, cell type and side. Defaults `"root_id"`, `"cell_type"`, `"side"`
#'   (some datasets call it `soma_side`).
#' @param sep Separator before the side letter. Default `"_"`.
#'
#' @return A data frame with columns `from`, `to`, `synapses`, and
#'   `laterality` (`"ipsilateral"`, `"contralateral"`, or `"midline"` when
#'   either end is a midline type), with attribute `"one_sided_types"`.
#'   Neurons with a missing or blank cell type become `"untyped"`.
#'
#' @examples
#' neurons <- data.frame(root_id = c("1", "2", "3", "4", "5"),
#'                       cell_type = c("DNa", "DNa", "INb", "INb", "VUM"),
#'                       side = c("left", "right", "left", "right", "left"))
#' neuron_edges <- data.frame(pre = c("1", "1", "2", "5"), post = c("3", "4", "4", "3"),
#'                            count = c(10, 2, 8, 5))
#' lateralize_type_edges(neuron_edges, neurons,
#'                       midline = data.frame(cell_type = "VUM"))
#'
#' @export
lateralize_type_edges <- function(neuron_edges, neurons, midline = NULL,
                                  pre_col = "pre", post_col = "post", weight_col = "count",
                                  id_col = "root_id", type_col = "cell_type", side_col = "side",
                                  sep = "_") {

  missing_e <- setdiff(c(pre_col, post_col, weight_col), names(neuron_edges))
  if (length(missing_e) > 0) {
    stop("neuron_edges has no column(s): ", paste(missing_e, collapse = ", "), call. = FALSE)
  }
  missing_n <- setdiff(c(id_col, type_col, side_col), names(neurons))
  if (length(missing_n) > 0) {
    stop("neurons has no column(s): ", paste(missing_n, collapse = ", "), call. = FALSE)
  }

  midline_types <- .midline_types(midline, "lateralize_type_edges")

  ids <- as.character(neurons[[id_col]])
  if (anyDuplicated(ids)) {
    stop("neurons has duplicate ", id_col, " values; it needs one row per neuron.", call. = FALSE)
  }
  types <- as.character(neurons[[type_col]])
  types[is.na(types) | types == ""] <- "untyped"
  .check_no_side_suffix(types, sep)

  raw_side <- tolower(trimws(as.character(neurons[[side_col]])))
  side <- ifelse(raw_side %in% c("left", "l"), "L",
                 ifelse(raw_side %in% c("right", "r"), "R", NA_character_))
  side[types %in% midline_types] <- "M"
  node <- ifelse(side == "M", types, paste0(types, sep, side))

  pre  <- match(as.character(neuron_edges[[pre_col]]),  ids)
  post <- match(as.character(neuron_edges[[post_col]]), ids)

  # Drop edges we can't place, and say how much was lost
  unknown_id <- is.na(pre) | is.na(post)
  no_side <- !unknown_id & (is.na(side[pre]) | is.na(side[post]))
  if (any(unknown_id)) {
    warning(sum(unknown_id), " edge(s) (", sum(neuron_edges[[weight_col]][unknown_id]),
            " synapses) dropped: a partner's ID isn't in `neurons`.", call. = FALSE)
  }
  if (any(no_side)) {
    bad_vals <- unique(neurons[[side_col]][is.na(side)])
    warning(sum(no_side), " edge(s) (", sum(neuron_edges[[weight_col]][no_side]),
            " synapses) dropped: a partner has no usable side (",
            paste(utils::head(bad_vals, 5), collapse = ", "),
            ") and its cell type isn't in `midline`.", call. = FALSE)
  }
  keep <- !unknown_id & !no_side

  edges <- data.frame(
    from      = node[pre[keep]],
    to        = node[post[keep]],
    synapses  = neuron_edges[[weight_col]][keep],
    side_from = side[pre[keep]],
    side_to   = side[post[keep]],
    stringsAsFactors = FALSE
  )

  result <- edges %>%
    dplyr::group_by(.data$from, .data$to) %>%
    dplyr::summarise(synapses  = sum(.data$synapses),
                     side_from = dplyr::first(.data$side_from),
                     side_to   = dplyr::first(.data$side_to),
                     .groups = "drop") %>%
    dplyr::mutate(laterality = dplyr::case_when(
      .data$side_from == "M" | .data$side_to == "M" ~ "midline",
      .data$side_from == .data$side_to              ~ "ipsilateral",
      TRUE                                          ~ "contralateral"
    )) %>%
    dplyr::select("from", "to", "synapses", "laterality") %>%
    as.data.frame(stringsAsFactors = FALSE)

  # Cell types (among those with edges) that only have cells on one side
  in_edges <- unique(c(result$from, result$to))
  lateral_nodes <- in_edges[.node_side(in_edges, sep) != "M"]
  lateral_base <- .base_name(lateral_nodes, sep)
  one_sided <- sort(names(which(table(lateral_base) == 1)))
  if (length(one_sided) > 0) {
    message(length(one_sided), " cell type(s) have cells on one side only, e.g. ",
            paste(utils::head(one_sided, 20), collapse = ", "),
            if (length(one_sided) > 20) ", ..." else "",
            ". Add any that are unpaired midline types to `midline`. ",
            "The full list is in attr(result, \"one_sided_types\").")
  }
  attr(result, "one_sided_types") <- one_sided

  result
}
