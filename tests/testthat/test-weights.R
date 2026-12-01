test_that("add_percent_columns computes percent_output and percent_input", {
  edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"), synapses = c(10, 5, 20))

  result <- add_percent_columns(edges, edges)

  expect_equal(result$percent_output, c(10 / 15 * 100, 5 / 15 * 100, 100))
  expect_equal(result$percent_input, c(100, 5 / 25 * 100, 20 / 25 * 100))
})

test_that("add_percent_columns works on an igraph object", {
  edges <- data.frame(from = c("A", "A"), to = c("B", "C"), synapses = c(10, 10))
  g <- igraph::graph_from_data_frame(edges)

  g2 <- add_percent_columns(g, edges)

  expect_equal(igraph::E(g2)$percent_output, c(50, 50))
})

test_that("scale_percent_within_graph scales the heaviest edge to scale_heaviest_to", {
  edges <- data.frame(from = c("A", "A"), to = c("B", "C"),
                       percent_output = c(60, 40), percent_input = c(100, 100))
  g <- igraph::graph_from_data_frame(edges)

  g2 <- scale_percent_within_graph(g, scale_heaviest_to = 35)

  expect_equal(max(igraph::E(g2)$scaled_within_graph_percent_output), 35)
  expect_equal(igraph::E(g2)$scaled_within_graph_percent_input, c(35, 35))
})
