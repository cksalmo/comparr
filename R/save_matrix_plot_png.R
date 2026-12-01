#' Save a matrix plot as a PNG, sized to keep tiles square
#'
#' @param plot A ggplot object (e.g. from [plot_sex_difference_matrices()]).
#' @param filename Output PNG path.
#' @param n_rows Number of matrix rows (used to compute plot height).
#' @param n_cols Number of matrix columns (used to compute plot width).
#' @param tile_size Inches per tile. Default `0.3`.
#' @param margin_x Extra inches reserved for row labels/legend. Default `3`.
#' @param margin_y Extra inches reserved for title/caption. Default `2`.
#'
#' @return Invisibly, the output `filename`.
#'
#' @examples
#' \donttest{
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' save_matrix_plot_png(p, tempfile(fileext = ".png"), n_rows = 5, n_cols = 5)
#' }
#'
#' @export
save_matrix_plot_png <- function(plot, filename, n_rows, n_cols,
                                  tile_size = 0.3,
                                  margin_x = 3,
                                  margin_y = 2) {

  width <- n_cols * tile_size + margin_x
  height <- n_rows * tile_size + margin_y

  ggplot2::ggsave(filename, plot, width = width, height = height, dpi = 300)
  message("Saved: ", filename, " at ", width, " x ", height, " inches")
  invisible(filename)
}
