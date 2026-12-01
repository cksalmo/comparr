#' Mock male dataset: neuron-to-neuron edges
#'
#' Synapse counts between the neurons in [mock_neurons_m]. Edges can be same-
#' side (ipsilateral) or opposite-side (contralateral), so
#' [lateralize_type_edges()] has both to show. [mock_type_edges_m] is built
#' from this table.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{pre}{Presynaptic neuron ID (a `root_id` in the neurons table).}
#'   \item{post}{Postsynaptic neuron ID.}
#'   \item{count}{Number of synapses.}
#' }
#' @seealso [mock_neurons_m], [mock_type_edges_m], [lateralize_type_edges()]
#' @examples
#' head(mock_edges_m)
"mock_edges_m"
