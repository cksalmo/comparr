#' Side-suffix helpers shared by the laterality functions
#'
#' Lateralised node names are `<cell_type><sep>L` / `<cell_type><sep>R`
#' (e.g. `DNp13_L`); midline cell types keep their plain name. These helpers
#' read a node's side and base cell type back out of its name, and find its
#' mirror twin, so the layout functions only ever need node names.
#'
#' @noRd
.side_suffixes <- function(sep = "_") {
  c(L = paste0(sep, "L"), R = paste0(sep, "R"))
}

#' Side of each node name: "L", "R", or "M" (midline, i.e. no side suffix)
#' @noRd
.node_side <- function(names, sep = "_") {
  sfx <- .side_suffixes(sep)
  names <- as.character(names)
  ifelse(endsWith(names, sfx[["L"]]), "L",
         ifelse(endsWith(names, sfx[["R"]]), "R", "M"))
}

#' Node names with any side suffix removed
#' @noRd
.base_name <- function(names, sep = "_") {
  names <- as.character(names)
  side <- .node_side(names, sep)
  strip <- side != "M"
  names[strip] <- substr(names[strip], 1, nchar(names[strip]) - nchar(sep) - 1)
  names
}

#' Mirror twin of each node name (`X_L` <-> `X_R`); NA for midline nodes
#' @noRd
.twin_name <- function(names, sep = "_") {
  side <- .node_side(names, sep)
  base <- .base_name(names, sep)
  ifelse(side == "L", paste0(base, sep, "R"),
         ifelse(side == "R", paste0(base, sep, "L"), NA_character_))
}

#' Midline cell types from the optional `midline` table
#'
#' Returns a character vector of cell types. If `midline` is `NULL`, warns
#' (doesn't stop) that nothing will be treated as midline.
#'
#' @param midline `NULL`, or a data frame with a `cell_type` column.
#' @param caller Name of the calling function, for the warning.
#' @noRd
.midline_types <- function(midline, caller) {
  if (is.null(midline)) {
    warning("No `midline` table supplied to ", caller, "(): every cell type is ",
            "split into left and right nodes, so unpaired midline cell types ",
            "will show up as one-sided nodes.", call. = FALSE)
    return(character(0))
  }
  if (!is.data.frame(midline) || !"cell_type" %in% names(midline)) {
    stop("`midline` must be a data frame with a `cell_type` column.", call. = FALSE)
  }
  unique(stats::na.omit(as.character(midline$cell_type)))
}

#' Stop if any cell type already ends in a side suffix
#'
#' Otherwise e.g. a real type `"X_L"` couldn't be told apart from the left
#' copy of `"X"`.
#' @noRd
.check_no_side_suffix <- function(types, sep = "_", what = "cell types") {
  types <- unique(stats::na.omit(as.character(types)))
  sfx <- .side_suffixes(sep)
  clash <- types[endsWith(types, sfx[["L"]]) | endsWith(types, sfx[["R"]])]
  if (length(clash) > 0) {
    stop("These ", what, " already end in '", sfx[["L"]], "' or '", sfx[["R"]],
         "', so side-suffixed names would be ambiguous: ",
         paste(utils::head(clash, 10), collapse = ", "),
         if (length(clash) > 10) ", ..." else "",
         ". Choose a different `sep`.", call. = FALSE)
  }
  invisible(TRUE)
}
