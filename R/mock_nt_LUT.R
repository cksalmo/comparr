#' Mock dataset: neurotransmitter table
#'
#' One neurotransmitter per mock cell type: acetylcholine, gaba, octopamine or
#' unknown.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{cell_type}{Cell type.}
#'   \item{consensus_neurotransmitter}{Neurotransmitter.}
#' }
#' @seealso [add_nt_attribute()]
#' @examples
#' head(mock_nt_LUT)
"mock_nt_LUT"
