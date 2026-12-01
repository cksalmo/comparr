#' Apply dimorphism updates to a lookup table
#'
#' Sets the dimorphism category of the cell types listed in
#' `dimorphism_overrides`, adding any that aren't in `dimorphism_LUT` yet.
#' Use it once, where the dimorphism table is built (e.g. in a data-prep
#' script), so every later analysis uses the same table: the package itself
#' never changes dimorphism calls on its own.
#'
#' @param dimorphism_LUT A data frame with a `cell_type` column and a
#'   dimorphism-classification column (see `dimorphism_col`).
#' @param dimorphism_overrides A named list where each name is a dimorphism
#'   category (e.g. `"Sex Specific"`, `"Dimorphic"`, `"Homologous"`) and each
#'   element is a character vector of cell types to put in that category. A
#'   cell type may appear in only one category. If `NULL` (the default),
#'   `dimorphism_LUT` is returned unchanged.
#' @param dimorphism_col Name of the dimorphism column in `dimorphism_LUT`. Default `"dimorphism"`.
#' @param drop_homologues If `TRUE` (default), cell types listed under a
#'   `"Homologous"` category in `dimorphism_overrides` are dropped from the
#'   returned table instead of being labelled. Cell types missing from a
#'   dimorphism table are treated as Homologous by [add_attributes()], so the
#'   result is the same either way; use `FALSE` to keep them as explicit rows.
#'
#' @return `dimorphism_LUT` with the updates applied.
#'
#' @examples
#' lut <- data.frame(cell_type = c("A", "B"), dimorphism = c("Homologous", "Homologous"))
#' update_dimorphism_LUT(lut, dimorphism_overrides = list("Sex Specific" = "A"))
#'
#' @export
update_dimorphism_LUT <- function(dimorphism_LUT,
                                   dimorphism_overrides = NULL,
                                   dimorphism_col = "dimorphism",
                                   drop_homologues = TRUE) {

  if (is.null(dimorphism_overrides) || length(dimorphism_overrides) == 0) {
    return(dimorphism_LUT)
  }
  if (!is.list(dimorphism_overrides) || is.null(names(dimorphism_overrides)) ||
      any(!nzchar(names(dimorphism_overrides)))) {
    stop("`dimorphism_overrides` must be a named list: category = character vector of cell types.",
         call. = FALSE)
  }

  updates <- dplyr::bind_rows(lapply(names(dimorphism_overrides), function(category) {
    tibble::tibble(cell_type = as.character(dimorphism_overrides[[category]]), dimorphism = category)
  })) %>%
    dplyr::filter(!is.na(cell_type))

  # A cell type in two categories is a contradiction, not something to resolve silently
  in_two <- updates %>%
    dplyr::distinct(cell_type, dimorphism) %>%
    dplyr::group_by(cell_type) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::summarise(categories = paste(dimorphism, collapse = " and "), .groups = "drop")
  if (nrow(in_two) > 0) {
    stop("These cell types are listed under more than one dimorphism category: ",
         paste0(in_two$cell_type, " (", in_two$categories, ")", collapse = ", "),
         ". List each cell type once.", call. = FALSE)
  }
  updates <- dplyr::distinct(updates)
  names(updates)[names(updates) == "dimorphism"] <- dimorphism_col

  missing_cells <- updates %>%
    dplyr::filter(!cell_type %in% dimorphism_LUT$cell_type)

  dimorphism_LUT <- dplyr::bind_rows(dimorphism_LUT, missing_cells)

  override_lookup <- stats::setNames(updates[[dimorphism_col]], updates$cell_type)

  dimorphism_LUT[[dimorphism_col]] <- ifelse(
    dimorphism_LUT$cell_type %in% names(override_lookup),
    override_lookup[dimorphism_LUT$cell_type],
    dimorphism_LUT[[dimorphism_col]]
  )

  if (drop_homologues && !is.null(dimorphism_overrides[["Homologous"]])) {
    dimorphism_LUT <- dimorphism_LUT %>%
      dplyr::filter(!cell_type %in% dimorphism_overrides[["Homologous"]])
  }

  dimorphism_LUT
}
