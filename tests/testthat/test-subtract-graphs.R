make_graph <- function(edges, vertices = NULL) {
  igraph::graph_from_data_frame(edges, directed = TRUE, vertices = vertices)
}

edge_table <- function(g) {
  e <- igraph::as_data_frame(g, what = "edges")
  e[order(e$from, e$to), ]
}

test_that("subtract_graphs gives graph_1 minus graph_2, counting missing edges as 0", {
  g1 <- make_graph(data.frame(from = c("A", "B"), to = c("C", "C"),
                              percent_input = c(60, 40), percent_output = c(10, 5)))
  g2 <- make_graph(data.frame(from = c("A", "D"), to = c("C", "C"),
                              percent_input = c(70, 30), percent_output = c(4, 8)))

  e <- edge_table(subtract_graphs(g1, g2))

  expect_equal(paste(e$from, e$to), c("A C", "B C", "D C"))
  expect_equal(e$percent_input_1, c(60, 40, 0))
  expect_equal(e$percent_input_2, c(70, 0, 30))
  expect_equal(e$difference_input, c(-10, 40, -30))
  expect_equal(e$abs_difference_input, c(10, 40, 30))
  expect_equal(e$difference_output, c(6, 5, -8))
})

test_that("subtract_graphs matches parallel edges on nt, never across NTs", {
  g1 <- make_graph(data.frame(from = c("A", "A"), to = c("C", "C"), nt = c("gaba", "acetylcholine"),
                              percent_input = c(30, 70), percent_output = c(1, 2)))
  g2 <- make_graph(data.frame(from = c("A", "A"), to = c("C", "C"), nt = c("acetylcholine", "gaba"),
                              percent_input = c(50, 50), percent_output = c(3, 4)))

  e <- igraph::as_data_frame(subtract_graphs(g1, g2), what = "edges")
  e <- e[order(e$nt), ]

  expect_equal(e$nt, c("acetylcholine", "gaba"))
  expect_equal(e$difference_input, c(20, -20))
})

test_that("subtract_graphs refuses duplicate edges it can't tell apart", {
  dup <- make_graph(data.frame(from = c("A", "A"), to = c("C", "C"),
                               percent_input = c(30, 70), percent_output = c(1, 2)))
  single <- make_graph(data.frame(from = "A", to = "C", percent_input = 50, percent_output = 3))

  expect_error(subtract_graphs(dup, single), "graph_1 has duplicate edges")
  expect_error(subtract_graphs(single, dup), "graph_2 has duplicate edges")
})

test_that("subtract_graphs keeps vertex attributes, preferring graph_1's", {
  g1 <- make_graph(data.frame(from = "A", to = "C", percent_input = 1, percent_output = 1),
                   vertices = data.frame(name = c("A", "C"), super_class = c("IN", NA), layer = c(1, 2)))
  g2 <- make_graph(data.frame(from = c("A", "B"), to = c("C", "C"), percent_input = 1, percent_output = 1),
                   vertices = data.frame(name = c("A", "B", "C"), super_class = c("DN", "AN", "MN"),
                                         dimorphism = c("Dimorphic", NA, "Homologous")))

  g <- subtract_graphs(g1, g2)
  v <- igraph::as_data_frame(g, what = "vertices")
  v <- v[order(v$name), ]

  expect_equal(v$super_class, c("IN", "AN", "MN"))
  expect_equal(v$layer, c(1, NA, 2))
  expect_equal(v$dimorphism, c("Dimorphic", NA, "Homologous"))
})

test_that("subtract_graphs combines vertex nt into mixed labels", {
  edges <- data.frame(from = c("A", "B", "D"), to = "C", percent_input = 1, percent_output = 1)
  g1 <- make_graph(edges, vertices = data.frame(
    name = c("A", "B", "C", "D"), nt = c("gaba", "mixed (acetylcholine, gaba)", "unknown", "")))
  g2 <- make_graph(edges, vertices = data.frame(
    name = c("A", "B", "C", "D"), nt = c("acetylcholine", "glutamate", "gaba", NA)))

  v <- igraph::as_data_frame(subtract_graphs(g1, g2), what = "vertices")
  v <- v[order(v$name), ]

  expect_equal(v$nt, c("mixed (acetylcholine, gaba)",
                       "mixed (acetylcholine, gaba, glutamate)",
                       "gaba",
                       "unknown"))
})

test_that("subtract_graphs uses custom labels and names other weight columns in full", {
  g1 <- make_graph(data.frame(from = "A", to = "C", weight = 5, synapses = 10))
  g2 <- make_graph(data.frame(from = "A", to = "C", weight = 2, synapses = 4))

  e <- igraph::as_data_frame(subtract_graphs(g1, g2, weight_cols = "weight", labels = c("m", "f")),
                             what = "edges")

  expect_true(all(c("weight_m", "weight_f", "difference_weight", "abs_difference_weight",
                    "synapses_m", "synapses_f") %in% names(e)))
  expect_equal(e$difference_weight, 3)
})

test_that("subtract_graphs validates its inputs", {
  g <- make_graph(data.frame(from = "A", to = "C", percent_input = 1, percent_output = 1))
  no_output <- make_graph(data.frame(from = "A", to = "C", percent_input = 1))

  expect_error(subtract_graphs(g, data.frame()), "must both be igraph objects")
  expect_error(subtract_graphs(g, g, labels = c("x", "x")), "two different suffixes")
  expect_error(subtract_graphs(g, no_output), "graph_2 has no edge attribute\\(s\\): percent_output")
})
