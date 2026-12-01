#' Expand a cell-type lookup table to left/right node names
#'
#' Lookup tables (dimorphism, NT, super_class) are keyed by plain cell type,
#' but a lateralised graph's nodes are named `<cell_type>_L`/`<cell_type>_R`
#' (see [lateralize_type_edges()]). This duplicates each row for the two
#' sides so the existing functions, e.g. [add_attributes()],
#' [add_nt_attribute()] and [amalgamate_nodes()], match them unchanged.
#' Midline cell types, and rows with a missing cell type, stay as one row.
#'
#' @param lut A data frame with a cell-type column.
#' @param midline Optional data frame with a `cell_type` column listing
#'   unpaired midline cell types. If `NULL`, a warning is given and every
#'   row is duplicated.
#' @param type_col Name of the cell-type column in `lut`. Default `"cell_type"`.
#' @param sep Separator before the side letter. Default `"_"`.
#'
#' @return `lut` with each non-midline row replaced by an `_L` and an `_R`
#'   row. All other columns are copied unchanged.
#'
#' @examples
#' lut <- data.frame(cell_type = c("DNa", "VUM"), dimorphism = c("Dimorphic", "Homologous"))
#' lateralize_lut(lut, midline = data.frame(cell_type = "VUM"))
#'
#' @export
lateralize_lut <- function(lut, midline = NULL, type_col = "cell_type", sep = "_") {

  if (!is.data.frame(lut) || !type_col %in% names(lut)) {
    stop("`lut` must be a data frame with a `", type_col, "` column.", call. = FALSE)
  }

  midline_types <- .midline_types(midline, "lateralize_lut")

  types <- as.character(lut[[type_col]])
  .check_no_side_suffix(types, sep)

  single <- is.na(types) | types %in% midline_types
  bilateral <- lut[!single, , drop = FALSE]

  left <- bilateral
  left[[type_col]] <- paste0(types[!single], sep, "L")
  right <- bilateral
  right[[type_col]] <- paste0(types[!single], sep, "R")

  kept <- lut[single, , drop = FALSE]
  kept[[type_col]] <- types[single]

  out <- dplyr::bind_rows(kept, left, right)
  rownames(out) <- NULL
  out
}
