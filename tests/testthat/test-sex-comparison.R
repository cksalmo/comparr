test_that("build_sex_comparison builds full and shared graphs/matrices", {
  nodes <- c("A", "B", "SS1")
  female_edges <- data.frame(from = c("A", "B", "SS1"), to = c("B", "SS1", "A"), synapses = c(10, 8, 6))
  male_edges <- data.frame(from = c("A", "B", "SS1"), to = c("B", "SS1", "A"), synapses = c(5, 4, 3))
  lut <- data.frame(cell_type = c("A", "B", "SS1"), dimorphism = c("Homologous", "Homologous", "Sex Specific"))

  result <- build_sex_comparison(nodes, female_edges, male_edges, lut,
                                  percent_threshold = 0, plot_matrices = FALSE)

  expect_true(igraph::is_igraph(result$g_female))
  expect_true(igraph::is_igraph(result$g_male))
  expect_equal(sort(result$shared_nodes), c("A", "B"))
  expect_equal(result$sex_specific_excluded, "SS1")
  expect_equal(dim(result$adj_female), c(3, 3))
})

test_that("plot_sex_difference_matrices produces three versions with a custom category override", {
  edges <- data.frame(from = c("A", "B"), to = c("C", "C"), synapses = c(10, 5))
  g_male <- igraph::graph_from_data_frame(edges)
  g_female <- igraph::graph_from_data_frame(edges)
  lut <- data.frame(cell_type = c("A", "B", "C"), dimorphism = c("Homologous", "Weird Category", "Homologous"))

  result <- plot_sex_difference_matrices(
    g_male, g_female, c("A", "B", "C"), lut,
    sex_specific_categories = c("Weird Category"),
    dimorphic_categories = character(0)
  )

  expect_equal(length(result$node_lists$v1), 3)
  # "B" carries the custom "Weird Category" label, so version 2 (which
  # excludes sex_specific_categories) should drop it.
  expect_false("B" %in% result$node_lists$v2)
  expect_true("B" %in% result$node_lists$v1)
})

test_that("save_matrix_plot and save_matrix_plot_png write files", {
  p <- ggplot2::ggplot(data.frame(x = 1, y = 1), ggplot2::aes(x, y)) + ggplot2::geom_point()

  pdf_path <- tempfile(fileext = ".pdf")
  save_matrix_plot(p, pdf_path, n_rows = 2, n_cols = 2)
  expect_true(file.exists(pdf_path))

  png_path <- tempfile(fileext = ".png")
  save_matrix_plot_png(p, png_path, n_rows = 2, n_cols = 2)
  expect_true(file.exists(png_path))
})
