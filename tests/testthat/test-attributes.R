test_that("add_attributes classifies an igraph object from name prefixes", {
  edges <- data.frame(from = c("b1", "IN00A001"), to = c("IN00A001", "DNp13"), synapses = c(5, 5))
  g <- igraph::graph_from_data_frame(edges)
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  g2 <- add_attributes(g, lut)

  expect_true("super_class" %in% igraph::vertex_attr_names(g2))
  expect_true("dimorphism" %in% igraph::vertex_attr_names(g2))
  # no classification table by default: a name without a known prefix is "Other"
  expect_equal(igraph::V(g2)["b1"]$super_class, "Other")
  expect_equal(igraph::V(g2)["DNp13"]$super_class, "DN")
  expect_equal(igraph::V(g2)["IN00A001"]$super_class, "IN")
})

test_that("a classification_table covers names without a super_class prefix", {
  edges <- data.frame(from = c("b1", "IN00A001"), to = c("IN00A001", "DNp13"), synapses = c(5, 5))
  g <- igraph::graph_from_data_frame(edges)
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  g2 <- add_attributes(g, lut, classification_table = list(MN = "b1"))

  expect_equal(igraph::V(g2)["b1"]$super_class, "MN")
  expect_equal(igraph::V(g2)["DNp13"]$super_class, "DN")
})

test_that("add_attributes respects a custom classification_table", {
  edges <- data.frame(from = "zzz1", to = "zzz2", synapses = 1)
  g <- igraph::graph_from_data_frame(edges)
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  g2 <- add_attributes(g, lut, classification_table = list(Widget = c("zzz1", "zzz2")))

  expect_equal(igraph::V(g2)$super_class, c("Widget", "Widget"))
})

test_that("add_attributes preserves existing informative attributes", {
  edges <- data.frame(from = "b1", to = "b2", synapses = 1)
  g <- igraph::graph_from_data_frame(edges)
  igraph::V(g)$super_class <- "CustomClass"
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  g2 <- add_attributes(g, lut)

  expect_equal(igraph::V(g2)$super_class, c("CustomClass", "CustomClass"))
})

test_that("add_attributes works on a data frame with a cell_type column", {
  df <- data.frame(cell_type = c("MN_a", "unknown_thing"))
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  df2 <- add_attributes(df, lut)

  expect_equal(df2$super_class, c("MN", "Other"))
})

test_that("add_nt_attribute joins neurotransmitter onto a graph and a data frame", {
  edges <- data.frame(from = "A", to = "B", synapses = 5)
  g <- igraph::graph_from_data_frame(edges)
  lut <- data.frame(cell_type = c("A", "B"), consensus_neurotransmitter = c("gaba", "acetylcholine"))

  g2 <- add_nt_attribute(g, lut)
  expect_equal(igraph::V(g2)$nt, c("gaba", "acetylcholine"))

  df <- data.frame(cell_type = c("A", "B"))
  df2 <- add_nt_attribute(df, lut)
  expect_equal(df2$consensus_neurotransmitter, c("gaba", "acetylcholine"))
})

test_that("add_nt_attribute preserves existing informative nt instead of overwriting with a failed lookup", {
  # "Amalgam" isn't in lut at all - simulates an amalgamate_nodes() node name
  # that will never match a raw-cell_type-keyed nt_LUT.
  edges <- data.frame(from = "Amalgam", to = "B", synapses = 5)
  g <- igraph::graph_from_data_frame(edges)
  igraph::V(g)$nt <- c("mixed (acetylcholine, gaba)", NA)
  igraph::E(g)$nt <- "mixed (acetylcholine, gaba)"
  lut <- data.frame(cell_type = "B", consensus_neurotransmitter = "gaba")

  g2 <- add_nt_attribute(g, lut)

  # Amalgam's pre-existing composite value survives; B's missing value gets filled in
  expect_equal(igraph::V(g2)["Amalgam"]$nt, "mixed (acetylcholine, gaba)")
  expect_equal(igraph::V(g2)["B"]$nt, "gaba")
  # The edge's existing value survives too, even though "Amalgam" (its "from"
  # node) has no lut entry to look up
  expect_equal(igraph::E(g2)$nt, "mixed (acetylcholine, gaba)")
})

test_that("add_nt_attribute treats NA/''/'unknown' as fillable on both igraph and data frame inputs", {
  edges <- data.frame(from = "A", to = "B", synapses = 5)
  g <- igraph::graph_from_data_frame(edges)
  igraph::V(g)$nt <- c("unknown", "")
  lut <- data.frame(cell_type = c("A", "B"), consensus_neurotransmitter = c("gaba", "acetylcholine"))

  g2 <- add_nt_attribute(g, lut)
  expect_equal(igraph::V(g2)$nt, c("gaba", "acetylcholine"))

  df <- data.frame(cell_type = c("A", "B"), consensus_neurotransmitter = c("unknown", NA))
  df2 <- add_nt_attribute(df, lut)
  expect_equal(df2$consensus_neurotransmitter, c("gaba", "acetylcholine"))
})
