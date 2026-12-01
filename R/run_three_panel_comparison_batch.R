#' Run run_three_panel_comparison() over multiple cell types, logging per-COI errors
#'
#' Loops [run_three_panel_comparison()] over `coi_vector`, catching and logging
#' errors per cell type rather than stopping the whole batch. Unlike the
#' original interactive version of this loop, every cell type's actual result
#' is retained and returned (not just an error log).
#'
#' @param coi_vector Character vector of cell types of interest.
#' @param female_type_edges Female dataset's cell-type edge table. See [run_three_panel_comparison()].
#' @param male_type_edges Male dataset's cell-type edge table. See [run_three_panel_comparison()].
#' @param dimorphism_LUT Dimorphism lookup table.
#' @param plot_threshold_pct Passed to [run_three_panel_comparison()]. Default `1`.
#' @param edge_width_scale_factor Passed to [run_three_panel_comparison()]. Default `10`.
#' @param save_pdf Passed to [run_three_panel_comparison()]. Default `FALSE` (batch runs
#'   typically cover many cell types; opt in per-call if you want PDFs for all of them).
#' @param check_plot_in_r Passed to [run_three_panel_comparison()]. Default `FALSE`, since
#'   batch runs aren't usually meant to be watched interactively.
#' @param output_dir Passed to [run_three_panel_comparison()]. Default `"."`.
#' @param hold_out Passed to [run_three_panel_comparison()]. Default `NULL`.
#' @param nt_consensus,nt_consensus_female,nt_consensus_male Passed to
#'   [run_three_panel_comparison()]. Default `NULL`.
#'
#' @return A list with `results` (named list of each successful COI's
#'   `run_three_panel_comparison()` output) and `errors` (named list of error
#'   messages for any COI that failed, keyed by COI; empty if all succeeded).
#'
#' @examples
#' edges <- data.frame(from = c("hubA", "n1"), to = c("n1", "hubA"), synapses = c(10, 5))
#' lut <- data.frame(cell_type = character(0), dimorphism = character(0))
#' run_three_panel_comparison_batch(c("hub"), edges, edges, lut)
#'
#' @export
run_three_panel_comparison_batch <- function(coi_vector,
                                              female_type_edges,
                                              male_type_edges,
                                              dimorphism_LUT,
                                              plot_threshold_pct = 1,
                                              edge_width_scale_factor = 10,
                                              save_pdf = FALSE,
                                              check_plot_in_r = FALSE,
                                              output_dir = ".",
                                              hold_out = NULL,
                                              nt_consensus = NULL,
                                              nt_consensus_female = NULL,
                                              nt_consensus_male = NULL) {

  results_list <- list()
  error_log <- list()

  for (coi in coi_vector) {
    message("--- Processing: ", coi, " ---")

    tryCatch({
      results_list[[coi]] <- run_three_panel_comparison(
        coi = coi,
        female_type_edges = female_type_edges,
        male_type_edges = male_type_edges,
        dimorphism_LUT = dimorphism_LUT,
        plot_threshold_pct = plot_threshold_pct,
        edge_width_scale_factor = edge_width_scale_factor,
        save_pdf = save_pdf,
        check_plot_in_r = check_plot_in_r,
        output_dir = output_dir,
        hold_out = hold_out,
        nt_consensus = nt_consensus,
        nt_consensus_female = nt_consensus_female,
        nt_consensus_male = nt_consensus_male
      )
      message("  Done: ", coi)
    }, error = function(e) {
      msg <- conditionMessage(e)
      message("  ERROR on ", coi, ": ", msg)
      error_log[[coi]] <<- msg
    })
  }

  if (length(error_log) == 0) {
    message("All COIs processed successfully.")
  } else {
    message("--- Error summary (", length(error_log), " of ", length(coi_vector), " failed) ---")
    for (coi in names(error_log)) {
      message("  ", coi, ": ", error_log[[coi]])
    }
  }

  list(results = results_list, errors = error_log)
}
