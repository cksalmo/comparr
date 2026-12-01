#' Mock dataset: midline cell types
#'
#' The unpaired midline cell types of the mock dataset (just `IN_r`), for the
#' `midline` argument of the laterality functions, which keep these types as
#' one node instead of splitting them into left and right.
#'
#' @format A data frame with one column, `cell_type`.
#' @seealso [lateralize_type_edges()], [lateralize_lut()]
#' @examples
#' head(mock_midline)
"mock_midline"
