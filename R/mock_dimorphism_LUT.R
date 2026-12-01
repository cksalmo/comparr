#' Mock dataset: dimorphism table
#'
#' Dimorphism calls for the mock cell types. Only Dimorphic and Sex Specific
#' types are listed: types missing from a dimorphism table count as Homologous.
#'
#' Cell type names are the super_class (`DN`, `AN`, `IN`, `MN`, `SN`) and a
#' letter used once, plus `_F` or `_M` for female-only and male-only types.
#' Built by `data-raw/mock_data.R`.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{cell_type}{Cell type.}
#'   \item{dimorphism}{`"Dimorphic"` or `"Sex Specific"`.}
#' }
#' @seealso [add_attributes()], [update_dimorphism_LUT()]
#' @examples
#' head(mock_dimorphism_LUT)
"mock_dimorphism_LUT"
