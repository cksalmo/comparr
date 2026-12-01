#' Mock male dataset: neurons
#'
#' One row per neuron of the made-up male connectome: 31 neurons in 16 cell
#' types. Every paired type has one neuron on each side; `IN_r` is an
#' unpaired midline type with one neuron (side `"midline"`). Its sex-specific
#' types are `IN_j_M` and `IN_k_M`.
#'
#' Cell type names are the super_class (`DN`, `AN`, `IN`, `MN`, `SN`) and a
#' letter used once, plus `_F` or `_M` for female-only and male-only types.
#' Built by `data-raw/mock_data.R`.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{root_id}{Neuron ID (character).}
#'   \item{cell_type}{Cell type.}
#'   \item{side}{`"left"`, `"right"` or `"midline"`.}
#' }
#' @seealso [mock_edges_m], [mock_type_edges_m], [mock_neurons_f], [mock_midline]
#' @examples
#' head(mock_neurons_m)
"mock_neurons_m"
