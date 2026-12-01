#' Classify nodes into super_class and dimorphism attributes
#'
#' Works on either an igraph object (adds vertex attributes) or a data frame
#' (adds columns). Existing `super_class`/`dimorphism` values are preserved;
#' only missing/uninformative values (`NA`, `""`, or `"Other"`) are filled in.
#'
#' `super_class` is taken, in order, from:
#' 1. an existing `super_class` value, if the node or row already has one;
#' 2. `classification_table`, if one is passed;
#' 3. the start of the cell type name: `"DN"`, `"AN"`, `"IN"`, `"MN"`,
#'    `"SN"` or `"SA"`.
#'
#' Anything else becomes `"Other"`. If your cell type names don't start with
#' their super_class (e.g. a motor neuron named `"iii1"`), pass a
#' `classification_table` or include a `super_class` column; otherwise those
#' types are classed `"Other"`, which affects layouts, node sizes and shapes.
#'
#' `dimorphism` is assigned from `dimorphism_LUT`, used as given (plus any
#' `dimorphism_overrides`, applied via [update_dimorphism_LUT()]). Cell types
#' missing from the table are `"Homologous"`. The table must give each cell
#' type one dimorphism value; a cell type with conflicting values is an error.
#'
#' @param x An igraph object or data frame. For data frames, a `cell_type`,
#'   `type`, or `name` column is used to identify cell types.
#' @param dimorphism_LUT A data frame with columns `cell_type` and `dimorphism`.
#' @param classification_table Optional named list where each name is a
#'   `super_class` label and each element is a character vector of cell types
#'   belonging to it, e.g. `list(MN = c("iii1", "tpn"))`. Needed only for cell
#'   types whose names don't start with their super_class. Default `NULL`: no
#'   table, so super_class comes from existing values and name prefixes only.
#' @param dimorphism_overrides Optional updates passed to
#'   [update_dimorphism_LUT()]. Default `NULL`: use `dimorphism_LUT` as given.
#'   Usually better applied once, where the table is built.
#'
#' @return `x` with `super_class` and `dimorphism` attributes/columns added or updated.
#'
#' @examples
#' edges <- data.frame(from = c("b1", "IN00A001"), to = c("IN00A001", "DNp13"), synapses = c(5, 5))
#' g <- igraph::graph_from_data_frame(edges)
#' lut <- data.frame(cell_type = character(0), dimorphism = character(0))
#' add_attributes(g, lut)
#'
#' @export
add_attributes <- function(x, dimorphism_LUT, classification_table = NULL, dimorphism_overrides = NULL) {


  is_uninformative <- function(v) is.na(v) | v == "" | v == "Other"

  # exact-match classification against the table, falling back to a generic
  # prefix convention, falling back to "Other"
  classify <- function(cell_types) {
    result <- rep(NA_character_, length(cell_types))
    for (category in names(classification_table)) {
      match_idx <- is.na(result) & cell_types %in% classification_table[[category]]
      result[match_idx] <- category
    }
    prefixes <- c("DN", "AN", "SN", "IN", "MN", "SA")
    for (prefix in prefixes) {
      match_idx <- is.na(result) & startsWith(cell_types, prefix)
      result[match_idx] <- prefix
    }
    result[is.na(result)] <- "Other"
    result
  }

  dimorphism_LUT <- update_dimorphism_LUT(dimorphism_LUT, dimorphism_overrides = dimorphism_overrides)

  # One dimorphism value per cell type: conflicting rows would make the result
  # depend on row order, so stop and name them instead
  conflicts <- dimorphism_LUT %>%
    dplyr::filter(!is.na(dimorphism), dimorphism != "") %>%
    dplyr::distinct(cell_type, dimorphism) %>%
    dplyr::group_by(cell_type) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::summarise(values = paste(dimorphism, collapse = " / "), .groups = "drop")
  if (nrow(conflicts) > 0) {
    stop("`dimorphism_LUT` gives these cell types more than one dimorphism value: ",
         paste0(conflicts$cell_type, " (", conflicts$values, ")", collapse = ", "),
         ". Resolve them where the table is built so each cell type has one value.",
         call. = FALSE)
  }

  is_graph <- inherits(x, "igraph")

  if (is_graph) {
    cell_types <- igraph::V(x)$name

    existing_super_class <- igraph::vertex_attr(x, "super_class")
    existing_dimorphism  <- igraph::vertex_attr(x, "dimorphism")
    if (is.null(existing_super_class)) existing_super_class <- rep(NA_character_, length(cell_types))
    if (is.null(existing_dimorphism))  existing_dimorphism  <- rep(NA_character_, length(cell_types))

    igraph::V(x)$super_class <- ifelse(!is_uninformative(existing_super_class),
                                        existing_super_class, classify(cell_types))

    igraph::V(x)$dimorphism <- dplyr::case_when(
      !is_uninformative(existing_dimorphism)                                                               ~ existing_dimorphism,
      cell_types %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Sex Specific", ]$cell_type             ~ "Sex Specific",
      cell_types %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Known Sex Specific", ]$cell_type       ~ "Sex Specific",
      cell_types %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Potentially Sex Specific", ]$cell_type ~ "Potentially Sex Specific",
      cell_types %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Dimorphic", ]$cell_type                ~ "Dimorphic",
      cell_types %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Known Dimorphic", ]$cell_type          ~ "Dimorphic",
      TRUE                                                                                                 ~ "Homologous"
    )

    return(x)
  }

  cell_col <- if ("cell_type" %in% names(x)) {
    "cell_type"
  } else if ("type" %in% names(x)) {
    "type"
  } else if ("name" %in% names(x)) {
    "name"
  } else {
    stop("Could not find cell type column. Expected 'cell_type', 'type', or 'name'")
  }

  if (!"super_class" %in% names(x)) x$super_class <- NA_character_
  if (!"dimorphism"  %in% names(x)) x$dimorphism  <- NA_character_

  x <- x %>%
    dplyr::mutate(super_class = ifelse(!is_uninformative(super_class), super_class, classify(.data[[cell_col]])))

  x <- x %>%
    dplyr::mutate(dimorphism = dplyr::case_when(
      !is_uninformative(dimorphism)                                                                             ~ dimorphism,
      .data[[cell_col]] %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Sex Specific", ]$cell_type            ~ "Sex Specific",
      .data[[cell_col]] %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Known Sex Specific", ]$cell_type      ~ "Sex Specific",
      .data[[cell_col]] %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Potentially Sex Specific", ]$cell_type ~ "Potentially Sex Specific",
      .data[[cell_col]] %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Dimorphic", ]$cell_type               ~ "Dimorphic",
      .data[[cell_col]] %in% dimorphism_LUT[dimorphism_LUT$dimorphism == "Known Dimorphic", ]$cell_type         ~ "Dimorphic",
      TRUE                                                                                                       ~ "Homologous"
    ))

  x
}
