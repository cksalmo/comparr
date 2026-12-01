test_that("plot_connectivity_matrix returns a ggplot object", {
  edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"), synapses = c(10, 5, 20))
  g <- igraph::graph_from_data_frame(edges)

  p <- plot_connectivity_matrix(g, max_weight = 20)

  expect_s3_class(p, "ggplot")
})

test_that("plot_connectivity_matrix accepts row/col groups without erroring", {
  edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"), synapses = c(10, 5, 20))
  g <- igraph::graph_from_data_frame(edges)

  p <- plot_connectivity_matrix(
    g, max_weight = 20,
    row_groups = list("Group1" = c("A", "B")),
    col_groups = list("Group1" = c("B", "C"))
  )

  expect_s3_class(p, "ggplot")
})
