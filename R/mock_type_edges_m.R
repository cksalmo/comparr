#' Mock male dataset: cell-type edges
#'
#' [mock_edges_m] summed by the cell types of each neuron pair (see
#' `data-raw/mock_data.R`). The input for the circuit and spoke-graph
#' functions, e.g. [run_three_panel_comparison()] with hub `"IN_a"`, which
#' has shared, female-only and male-only inputs, outputs and reciprocal
#' partners.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{from}{Presynaptic cell type.}
#'   \item{to}{Postsynaptic cell type.}
#'   \item{synapses}{Total synapses.}
#' }
#' @seealso [mock_edges_m], [mock_type_edges_f], [run_three_panel_comparison()]
#' @examples
#' head(mock_type_edges_m)
"mock_type_edges_m"
