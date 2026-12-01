#' Amalgamate nodes in a circuit edge list and return an attributed igraph object
#'
#' @param edges A data frame of edges to amalgamate, with columns `from`, `to`, `synapses`.
#'   Typically a filtered circuit-of-interest edge list (e.g. `coi_f` or `coi_m`).
#' @param amalgamation_groups A named list where each name is the new amalgamated node name
#'   and each element is a character vector of cell types to collapse into that node.
#'   e.g. list("Female_INs" = c("IN06B038", "IN06B071"), "Female_SS" = c("INFST069", "INFST010"))
#' @param full_edges The complete edge list used to compute percent_input and percent_output
#'   columns relative to the full connectome, not just the COI.
#' @param dimorphism_lut A data frame with columns `cell_type` and the column named by
#'   `dimorphism_col`. As in [add_attributes()], it only needs to list the
#'   non-homologous types: any cell type missing from it (or listed with a
#'   blank value) is treated as `"Homologous"`, for merged and unmerged nodes
#'   alike.
#' @param nt_lut A data frame with columns `cell_type` and the column named by `nt_col`.
#' @param super_class_lut A data frame with columns `cell_type` and the column named by
#'   `super_class_col`.
#' @param dimorphism_col Name of the dimorphism column in `dimorphism_lut`. Default: `"dimorphism"`.
#' @param nt_col Name of the neurotransmitter column in `nt_lut`. Default: `"consensus_neurotransmitter"`.
#' @param super_class_col Name of the super_class column in `super_class_lut`. Default: `"super_class"`.
#' @param allow_parallel_nt_edges If TRUE, parallel edges are created between node pairs where
#'   the pre-synaptic node has multiple NT subgroups, with `nt` as an edge attribute and synapses
#'   summed within each NT group separately. The amalgamated node's own `nt` attribute reflects
#'   this too: a group whose members turn out to share one real NT still gets that value
#'   directly, and only a group with genuinely multiple distinct NTs gets a `"mixed (...)"`
#'   label naming them - it's never a blanket `"mixed"` regardless of actual composition.
#'   Default: FALSE.
#' @param group_gaba_glu If TRUE, glutamate is remapped to gaba before validation and attribute
#'   assignment, allowing GABA and glutamate cells to be amalgamated into the same group without
#'   triggering an NT conflict. Node and edge `nt` attributes will show `"gaba"` for glutamate
#'   cells. A reminder message is printed when this is active. Default: TRUE.
#'
#' @return A directed igraph object with node attributes `super_class`, `dimorphism`, `nt`,
#'   and edge attributes `synapses`, `percent_input`, `percent_output`, and `nt`.
#'   Ready for [scale_percent_within_graph()] and export to Cytoscape.
#'
#' @details Validation has two levels. Hard errors (function stops): conflicting `super_class`,
#'   dimorphism, or NT values within a group (unless `allow_parallel_nt_edges = TRUE` or
#'   `group_gaba_glu = TRUE` applies). Soft warnings (message printed, function continues):
#'   a group whose members are all missing from `super_class_lut` receives `"unknown"` for
#'   all node attributes (this usually means a typo in `amalgamation_groups`). Dimorphism is
#'   never missing, since unlisted types are Homologous: a group of all-homologous members is
#'   `"Homologous"`, and a group mixing e.g. a Dimorphic type with an unlisted one stops with
#'   a dimorphism conflict. Cell
#'   types found in `super_class_lut` but missing specifically from `nt_lut`
#'   are also flagged by name, and the group's attribute falls back to another member's real
#'   value if one is available (only falling back to `"unknown"` if every found member is
#'   missing that attribute) - a member missing an attribute can no longer silently blank out
#'   the whole group when a different member has a real value. Separately, edge-level `nt` is
#'   assigned per raw (pre-amalgamation) `from` cell type by matching against `nt_lut`; any
#'   `from` type with no `nt_lut` entry produces `nt = NA` on its edges, and this is now flagged
#'   by name via `message()` before those edges are built - this is typically the largest source
#'   of `NA`/empty edge `nt` values, since it applies to every individual edge regardless of
#'   amalgamation-group validation. Cell types not in any amalgamation group pass through
#'   unchanged. Self-loops created by amalgamation are dropped. The original LUTs are not modified.
#'
#' @examples
#' edges <- data.frame(from = c("A", "B"), to = c("C", "C"), synapses = c(10, 5))
#' lut <- data.frame(cell_type = c("A", "B", "C"),
#'                    super_class = c("IN", "IN", "MN"),
#'                    dimorphism = "Homologous",
#'                    consensus_neurotransmitter = "gaba")
#' amalgamate_nodes(
#'   edges = edges,
#'   amalgamation_groups = list("AB_amalgam" = c("A", "B")),
#'   full_edges = edges,
#'   dimorphism_lut = lut, nt_lut = lut, super_class_lut = lut
#' )
#'
#' @export
amalgamate_nodes <- function(edges, amalgamation_groups, full_edges,
                              dimorphism_lut, nt_lut, super_class_lut,
                              dimorphism_col          = "dimorphism",
                              nt_col                  = "consensus_neurotransmitter",
                              super_class_col         = "super_class",
                              allow_parallel_nt_edges = FALSE,
                              group_gaba_glu          = TRUE) {

  if (group_gaba_glu)
    message("Reminder: GABA and glutamate are currently being treated as equivalent. ",
            "If they shouldn't be allowed to amalgamate, set group_gaba_glu = FALSE.")

  missing_dim <- setdiff(c("cell_type", dimorphism_col),  names(dimorphism_lut))
  missing_nt  <- setdiff(c("cell_type", nt_col),          names(nt_lut))
  missing_sc  <- setdiff(c("cell_type", super_class_col), names(super_class_lut))
  if (length(missing_dim) > 0)
    stop(paste0("dimorphism_lut is missing columns: ",  paste(missing_dim, collapse = ", ")))
  if (length(missing_nt) > 0)
    stop(paste0("nt_lut is missing columns: ",          paste(missing_nt,  collapse = ", ")))
  if (length(missing_sc) > 0)
    stop(paste0("super_class_lut is missing columns: ", paste(missing_sc,  collapse = ", ")))

  cell_attrs <- super_class_lut %>%
    dplyr::select(cell_type, super_class = dplyr::all_of(super_class_col)) %>%
    dplyr::left_join(
      dimorphism_lut %>% dplyr::select(cell_type, dimorphism = dplyr::all_of(dimorphism_col)),
      by = "cell_type"
    ) %>%
    dplyr::left_join(
      nt_lut %>% dplyr::select(cell_type, nt = dplyr::all_of(nt_col)),
      by = "cell_type"
    ) %>%
    # Same convention as add_attributes(): a cell type missing from
    # dimorphism_lut (or listed with a blank value) is Homologous. Done
    # before validation, so a group of all-homologous members is Homologous,
    # and a listed type grouped with an unlisted one is a real conflict.
    dplyr::mutate(dimorphism = dplyr::if_else(is.na(dimorphism) | dimorphism == "",
                                              "Homologous", dimorphism))

  cell_attrs_val <- cell_attrs %>%
    dplyr::mutate(nt = if (group_gaba_glu) dplyr::if_else(nt == "glutamate", "gaba", nt) else nt)

  errors          <- list()
  warnings        <- list()
  validated_attrs <- list()

  for (group_name in names(amalgamation_groups)) {
    members <- amalgamation_groups[[group_name]]
    attrs   <- cell_attrs_val %>% dplyr::filter(cell_type %in% members)

    missing <- setdiff(members, attrs$cell_type)
    if (length(missing) > 0)
      warnings[[group_name]] <- c(warnings[[group_name]],
                                   paste0("  Not found in LUTs: ", paste(missing, collapse = ", ")))

    # A cell_type can be present in super_class_lut (so it passes the check
    # above) but still missing specifically from nt_lut, leaving attrs$nt
    # NA for that row - a real gap distinct from "not found in LUTs at all",
    # and one that n_distinct() alone won't catch if it's the only member
    # (or every member shares the same NA).
    missing_nt <- attrs$cell_type[is.na(attrs$nt)]
    if (length(missing_nt) > 0)
      warnings[[group_name]] <- c(warnings[[group_name]],
                                   paste0("  Present in super_class_lut but missing from nt_lut (nt is NA): ",
                                          paste(missing_nt, collapse = ", ")))

    if (dplyr::n_distinct(attrs$super_class) > 1) {
      conflicts <- attrs %>% dplyr::distinct(cell_type, super_class) %>% dplyr::arrange(super_class)
      errors[[group_name]] <- c(errors[[group_name]],
                                 paste0("  Conflicting ", super_class_col, ":\n",
                                        paste0("    ", conflicts$cell_type, " -> ", conflicts$super_class, collapse = "\n")))
    }

    if (dplyr::n_distinct(attrs$dimorphism) > 1) {
      conflicts <- attrs %>% dplyr::distinct(cell_type, dimorphism) %>% dplyr::arrange(dimorphism)
      errors[[group_name]] <- c(errors[[group_name]],
                                 paste0("  Conflicting ", dimorphism_col, ":\n",
                                        paste0("    ", conflicts$cell_type, " -> ", conflicts$dimorphism, collapse = "\n")))
    }

    if (!allow_parallel_nt_edges && dplyr::n_distinct(attrs$nt) > 1) {
      conflicts <- attrs %>% dplyr::distinct(cell_type, nt) %>% dplyr::arrange(nt)
      errors[[group_name]] <- c(errors[[group_name]],
                                 paste0("  Conflicting ", nt_col, ":\n",
                                        paste0("    ", conflicts$cell_type, " -> ", conflicts$nt, collapse = "\n")))
    }

    if (!group_name %in% names(errors)) {
      # Prefer a non-NA value among found members rather than blindly taking
      # row 1 - a member missing from nt_lut (etc.) specifically shouldn't
      # be able to blank out the whole group's attribute when another member
      # actually has a real value.
      first_non_na <- function(x) {
        x <- x[!is.na(x)]
        if (length(x) > 0) x[1] else NA_character_
      }

      sc_val  <- if (nrow(attrs) > 0) first_non_na(attrs$super_class) else NA_character_
      dim_val <- if (nrow(attrs) > 0) first_non_na(attrs$dimorphism)  else NA_character_

      # allow_parallel_nt_edges = TRUE previously hardcoded every group's node
      # nt to the literal string "mixed", regardless of whether that
      # particular group actually had more than one distinct NT - the real
      # diversity only ever showed up on the edges (grouped by from/to/nt),
      # never on the amalgamated node itself. Now: a group with only one
      # distinct real NT among its members gets that value directly (same as
      # the non-parallel case), and only a group with genuinely multiple
      # distinct NTs gets a "mixed (...)" label naming them.
      distinct_nt <- unique(attrs$nt[!is.na(attrs$nt)])
      nt_val <- if (length(distinct_nt) == 0) {
        NA_character_
      } else if (length(distinct_nt) == 1) {
        distinct_nt
      } else {
        paste0("mixed (", paste(sort(distinct_nt), collapse = ", "), ")")
      }

      validated_attrs[[group_name]] <- tibble::tibble(
        cell_type   = group_name,
        super_class = if (is.na(sc_val))  "unknown" else sc_val,
        dimorphism  = if (is.na(dim_val)) "unknown" else dim_val,
        nt          = if (is.na(nt_val))  "unknown" else nt_val
      )
    }
  }

  if (length(warnings) > 0) {
    message(
      "Note! The following groupings are based on cell_types not present in LUTs. ",
      "If this is intentional, great! Otherwise, look for errors in your amalgamation_groups.\n\n",
      paste0(sapply(names(warnings), function(g) {
        paste0("Group '", g, "':\n", paste(warnings[[g]], collapse = "\n"))
      }), collapse = "\n\n")
    )
  }

  if (length(errors) > 0) {
    stop(paste0(
      "Amalgamation failed - invalid groupings detected:\n\n",
      paste0(sapply(names(errors), function(g) {
        paste0("Group '", g, "':\n", paste(errors[[g]], collapse = "\n"))
      }), collapse = "\n\n")
    ))
  }

  node_map <- unlist(lapply(names(amalgamation_groups), function(group_name) {
    stats::setNames(rep(group_name, length(amalgamation_groups[[group_name]])),
                     amalgamation_groups[[group_name]])
  }))

  join_nt <- function(df) {
    nt_lookup <- nt_lut %>%
      dplyr::select(cell_type, nt = dplyr::all_of(nt_col)) %>%
      dplyr::mutate(nt = if (group_gaba_glu) dplyr::if_else(nt == "glutamate", "gaba", nt) else nt)
    df %>%
      dplyr::ungroup() %>%
      dplyr::left_join(nt_lookup, by = c("from" = "cell_type"))
  }

  apply_map_with_nt <- function(df) {
    df %>%
      dplyr::ungroup() %>%
      dplyr::mutate(
        from = dplyr::if_else(from %in% names(node_map), node_map[from], from),
        to   = dplyr::if_else(to   %in% names(node_map), node_map[to],   to)
      ) %>%
      dplyr::filter(from != to) %>%
      dplyr::group_by(from, to, nt) %>%
      dplyr::summarise(synapses = sum(synapses), .groups = "drop")
  }

  apply_map_no_nt <- function(df) {
    df <- dplyr::ungroup(df)
    from_nt_map <- df %>%
      dplyr::mutate(from = dplyr::if_else(from %in% names(node_map), node_map[from], from)) %>%
      dplyr::distinct(from, nt)
    df %>%
      dplyr::mutate(
        from = dplyr::if_else(from %in% names(node_map), node_map[from], from),
        to   = dplyr::if_else(to   %in% names(node_map), node_map[to],   to)
      ) %>%
      dplyr::filter(from != to) %>%
      dplyr::group_by(from, to) %>%
      dplyr::summarise(synapses = sum(synapses), .groups = "drop") %>%
      dplyr::left_join(from_nt_map, by = "from", relationship = "many-to-many")
  }

  # join_nt() assigns each edge's nt purely by matching its raw "from" cell
  # type against nt_lut, independent of the group validation above (which
  # only checks declared amalgamation_groups members, not every "from" node
  # actually present in edges). Any "from" type missing from nt_lut gets
  # nt = NA on every edge it originates - flag that here rather than let it
  # pass silently, since this is likely the largest source of NA edge nt.
  missing_from_nt <- setdiff(unique(edges$from), nt_lut$cell_type)
  if (length(missing_from_nt) > 0)
    message(
      "Note! The following 'from' cell types in `edges` have no entry in nt_lut ",
      "and will have nt = NA on their edges:\n  ",
      paste(missing_from_nt, collapse = ", ")
    )

  edges_with_nt      <- join_nt(edges)
  full_edges_with_nt <- join_nt(full_edges)

  if (allow_parallel_nt_edges) {
    edges_amal      <- apply_map_with_nt(edges_with_nt)
    full_edges_amal <- apply_map_with_nt(full_edges_with_nt)
  } else {
    edges_amal      <- apply_map_no_nt(edges_with_nt)
    full_edges_amal <- apply_map_no_nt(full_edges_with_nt)
  }

  edges_amal <- add_percent_columns(edges_amal, full_edges_amal)

  g <- igraph::graph_from_data_frame(edges_amal, directed = TRUE)
  igraph::E(g)$nt <- edges_amal$nt

  all_node_attrs <- dplyr::bind_rows(cell_attrs_val, dplyr::bind_rows(validated_attrs))

  node_order <- data.frame(cell_type = igraph::V(g)$name) %>%
    dplyr::left_join(all_node_attrs, by = "cell_type")

  igraph::V(g)$super_class <- node_order$super_class
  # Ungrouped nodes missing from super_class_lut aren't in cell_attrs at all;
  # they're still Homologous by the same convention. (Group nodes always
  # have a value here: their own, or "unknown".)
  igraph::V(g)$dimorphism  <- dplyr::if_else(is.na(node_order$dimorphism),
                                              "Homologous", node_order$dimorphism)
  igraph::V(g)$nt          <- node_order$nt

  missing_nodes <- setdiff(names(amalgamation_groups), igraph::V(g)$name)
  if (length(missing_nodes) > 0) {
    g <- igraph::add_vertices(g, length(missing_nodes), name = missing_nodes)
    for (node in missing_nodes) {
      attrs <- validated_attrs[[node]]
      igraph::V(g)[node]$super_class <- if (!is.null(attrs)) attrs$super_class else "unknown"
      igraph::V(g)[node]$dimorphism  <- if (!is.null(attrs)) attrs$dimorphism  else "unknown"
      igraph::V(g)[node]$nt          <- if (!is.null(attrs)) attrs$nt          else "unknown"
    }
  }

  g
}
