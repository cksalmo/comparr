test_that("get_connected_nodes finds inputs above a percent-each-node threshold", {
  edges <- data.frame(from = c("A", "B", "C"), to = c("D", "D", "D"), synapses = c(90, 5, 5))
  g <- igraph::graph_from_data_frame(edges)

  result <- get_connected_nodes(g, "D", threshold = 50, direction = "in")

  expect_equal(result$partner_node, "A")
  expect_equal(result$percent, 90)
})

test_that("get_connected_nodes percent_of_partner mode works", {
  edges <- data.frame(from = c("A", "X"), to = c("B", "B"), synapses = c(90, 10))
  g <- igraph::graph_from_data_frame(edges)

  result <- get_connected_nodes(g, "A", threshold = 50, direction = "out", mode = "percent_of_partner")

  expect_equal(result$partner_node, "B")
  expect_equal(result$percent, 90)
})

test_that("get_connected_nodes percent-of-total mode works", {
  edges <- data.frame(from = c("A", "B"), to = c("X", "X"), synapses = c(80, 20))
  g <- igraph::graph_from_data_frame(edges)

  result <- get_connected_nodes(g, "X", threshold = 50, direction = "in", mode = "percent of total")

  expect_equal(result$partner_node, "A")
})

test_that("get_connected_nodes accepts spaces or underscores in mode names", {
  edges <- data.frame(from = c("A", "B", "C"), to = c("D", "D", "D"), synapses = c(90, 5, 5))
  g <- igraph::graph_from_data_frame(edges)

  expect_equal(get_connected_nodes(g, "D", 50, direction = "in", mode = "percent_each_node"),
               get_connected_nodes(g, "D", 50, direction = "in", mode = "percent each node"))
  expect_equal(get_connected_nodes(g, "D", 50, direction = "in", mode = "percent_of_total"),
               get_connected_nodes(g, "D", 50, direction = "in", mode = "percent of total"))
  expect_equal(get_connected_nodes(g, "A", 50, direction = "out", mode = "percent of partner"),
               get_connected_nodes(g, "A", 50, direction = "out", mode = "percent_of_partner"))
})

test_that("get_connected_nodes errors on an unknown mode or direction instead of returning NULL", {
  g <- igraph::graph_from_data_frame(data.frame(from = "A", to = "D", synapses = 1))

  expect_error(get_connected_nodes(g, "D", 1, mode = "percent_each_partner"),
               "Unknown mode 'percent_each_partner'")
  expect_error(get_connected_nodes(g, "D", 1, direction = "outgoing"),
               "Unknown direction 'outgoing'")
})

test_that("get_connected_nodes names start nodes that aren't in the graph", {
  g <- igraph::graph_from_data_frame(data.frame(from = "A", to = "D", synapses = 1))

  expect_error(get_connected_nodes(g, c("D", "INFXXX968_f"), 1, direction = "out",
                                   mode = "percent_of_partner"),
               "Not a node in g: 'INFXXX968_f'")
})

test_that("amalgamate_nodes collapses a group into a single attributed node", {
  edges <- data.frame(from = c("A", "B"), to = c("C", "C"), synapses = c(10, 5))
  lut <- data.frame(cell_type = c("A", "B", "C"),
                     super_class = c("IN", "IN", "MN"),
                     dimorphism = "Homologous",
                     consensus_neurotransmitter = "gaba")

  g <- amalgamate_nodes(
    edges = edges,
    amalgamation_groups = list("AB_amalgam" = c("A", "B")),
    full_edges = edges,
    dimorphism_lut = lut, nt_lut = lut, super_class_lut = lut
  )

  expect_true("AB_amalgam" %in% igraph::V(g)$name)
  expect_false(any(c("A", "B") %in% igraph::V(g)$name))
  amal_edge <- igraph::E(g)[igraph::V(g)["AB_amalgam"] %--% igraph::V(g)["C"]]
  expect_equal(amal_edge$synapses, 15)
})

test_that("amalgamate_nodes errors on conflicting super_class within a group", {
  edges <- data.frame(from = c("A", "B"), to = c("C", "C"), synapses = c(10, 5))
  lut <- data.frame(cell_type = c("A", "B", "C"),
                     super_class = c("IN", "MN", "MN"),
                     dimorphism = "Homologous",
                     consensus_neurotransmitter = "gaba")

  expect_error(
    amalgamate_nodes(
      edges = edges,
      amalgamation_groups = list("AB_amalgam" = c("A", "B")),
      full_edges = edges,
      dimorphism_lut = lut, nt_lut = lut, super_class_lut = lut
    ),
    "Conflicting"
  )
})

test_that("amalgamate_nodes warns when a group member is present in super_class_lut but missing from nt_lut", {
  edges <- data.frame(from = c("X", "C"), to = c("C", "D"), synapses = c(10, 5))
  sc_lut  <- data.frame(cell_type = c("X", "C", "D"), super_class = c("IN", "IN", "MN"))
  dim_lut <- data.frame(cell_type = c("X", "C", "D"), dimorphism = "Homologous")
  # X absent from nt_lut entirely - present in super_class_lut/dimorphism_lut, missing only here.
  # A single-member group with a uniformly-missing nt doesn't trip the
  # n_distinct() conflict check (there's nothing to conflict with), so this
  # warning is the only signal that anything is actually missing.
  nt_lut  <- data.frame(cell_type = c("C", "D"), consensus_neurotransmitter = c("gaba", "gaba"))

  expect_message(
    g <- amalgamate_nodes(
      edges = edges,
      amalgamation_groups = list("X_amalgam" = c("X")),
      full_edges = edges,
      dimorphism_lut = dim_lut, nt_lut = nt_lut, super_class_lut = sc_lut
    ),
    "missing from nt_lut"
  )

  expect_equal(igraph::V(g)[igraph::V(g)$name == "X_amalgam"]$nt, "unknown")
})

test_that("amalgamate_nodes warns about 'from' cell types missing from nt_lut at the edge level", {
  edges <- data.frame(from = c("X", "Y"), to = c("C", "C"), synapses = c(10, 5))
  lut <- data.frame(cell_type = c("X", "Y", "C"),
                     super_class = "IN",
                     dimorphism = "Homologous")
  # X absent from nt_lut - not part of any amalgamation group, so only the
  # edge-level check (not the group-level one) should catch this. An
  # unrelated, non-empty group is used rather than list() - passing an
  # empty amalgamation_groups list is a separate pre-existing bug (node_map
  # ends up NULL, and dplyr::if_else() errors on a NULL `true` argument even
  # though that branch is never selected), out of scope for this fix.
  nt_lut <- data.frame(cell_type = c("Y", "C"), consensus_neurotransmitter = "gaba")

  expect_message(
    g <- amalgamate_nodes(
      edges = edges,
      amalgamation_groups = list("unrelated_group" = c("Z")),
      full_edges = edges,
      dimorphism_lut = lut, nt_lut = nt_lut, super_class_lut = lut
    ),
    "will have nt = NA on their edges"
  )

  x_to_c <- igraph::E(g)[igraph::V(g)["X"] %--% igraph::V(g)["C"]]
  expect_true(is.na(x_to_c$nt))
})

test_that("amalgamate_nodes with allow_parallel_nt_edges gives a group its real nt when members agree, not a blanket 'mixed'", {
  edges <- data.frame(from = c("A", "B"), to = c("C", "C"), synapses = c(10, 5))
  lut <- data.frame(cell_type = c("A", "B", "C"),
                     super_class = "IN",
                     dimorphism = "Homologous",
                     consensus_neurotransmitter = "gaba")

  g <- amalgamate_nodes(
    edges = edges,
    amalgamation_groups = list("AB_amalgam" = c("A", "B")),
    full_edges = edges,
    dimorphism_lut = lut, nt_lut = lut, super_class_lut = lut,
    allow_parallel_nt_edges = TRUE
  )

  # A and B share the same real nt (gaba) - even with allow_parallel_nt_edges
  # on, there's no actual mixing here, so the node should get "gaba" directly,
  # not the previous unconditional "mixed".
  expect_equal(igraph::V(g)[igraph::V(g)$name == "AB_amalgam"]$nt, "gaba")
})

test_that("amalgamate_nodes with allow_parallel_nt_edges labels genuine NT diversity by name and creates parallel edges", {
  edges <- data.frame(from = c("A", "B"), to = c("C", "C"), synapses = c(10, 5))
  sc_lut  <- data.frame(cell_type = c("A", "B", "C"), super_class = "IN")
  dim_lut <- data.frame(cell_type = c("A", "B", "C"), dimorphism = "Homologous")
  nt_lut  <- data.frame(cell_type = c("A", "B", "C"),
                        consensus_neurotransmitter = c("acetylcholine", "gaba", "gaba"))

  g <- amalgamate_nodes(
    edges = edges,
    amalgamation_groups = list("AB_amalgam" = c("A", "B")),
    full_edges = edges,
    dimorphism_lut = dim_lut, nt_lut = nt_lut, super_class_lut = sc_lut,
    allow_parallel_nt_edges = TRUE
  )

  node_nt <- igraph::V(g)[igraph::V(g)$name == "AB_amalgam"]$nt
  expect_true(grepl("^mixed \\(", node_nt))
  expect_true(grepl("acetylcholine", node_nt))
  expect_true(grepl("gaba", node_nt))

  amal_edges <- igraph::E(g)[igraph::V(g)["AB_amalgam"] %--% igraph::V(g)["C"]]
  expect_setequal(amal_edges$nt, c("acetylcholine", "gaba"))
})

test_that("amalgamate_nodes treats cell types missing from dimorphism_lut as Homologous", {
  # dimorphism_lut lists only the non-homologous type D, as consensus_dimorphism_LUT does
  edges   <- data.frame(from = c("A", "B", "C"), to = c("D", "D", "D"), synapses = c(10, 5, 3))
  sc_lut  <- data.frame(cell_type = c("A", "B", "C", "D"), super_class = "IN")
  nt_lut  <- data.frame(cell_type = c("A", "B", "C", "D"), consensus_neurotransmitter = "gaba")
  dim_lut <- data.frame(cell_type = c("D", "C"), dimorphism = c("Dimorphic", ""))

  g <- suppressMessages(amalgamate_nodes(
    edges = edges,
    amalgamation_groups = list("AB_amalgam" = c("A", "B")),
    full_edges = edges,
    dimorphism_lut = dim_lut, nt_lut = nt_lut, super_class_lut = sc_lut
  ))
  dim <- stats::setNames(igraph::V(g)$dimorphism, igraph::V(g)$name)

  expect_equal(dim[["AB_amalgam"]], "Homologous")   # all members unlisted
  expect_equal(dim[["C"]], "Homologous")            # unmerged, blank value
  expect_equal(dim[["D"]], "Dimorphic")             # listed values untouched
})

test_that("amalgamate_nodes treats a listed type grouped with an unlisted one as a dimorphism conflict", {
  edges   <- data.frame(from = c("A", "B"), to = c("C", "C"), synapses = c(10, 5))
  sc_lut  <- data.frame(cell_type = c("A", "B", "C"), super_class = "IN")
  nt_lut  <- data.frame(cell_type = c("A", "B", "C"), consensus_neurotransmitter = "gaba")
  dim_lut <- data.frame(cell_type = "A", dimorphism = "Dimorphic")

  expect_error(
    suppressMessages(amalgamate_nodes(
      edges = edges,
      amalgamation_groups = list("AB_amalgam" = c("A", "B")),
      full_edges = edges,
      dimorphism_lut = dim_lut, nt_lut = nt_lut, super_class_lut = sc_lut
    )),
    "Conflicting dimorphism"
  )
})

test_that("amalgamate_nodes still marks a group of members missing from every LUT as unknown", {
  edges   <- data.frame(from = c("A", "Y"), to = c("C", "C"), synapses = c(10, 5))
  sc_lut  <- data.frame(cell_type = c("A", "C"), super_class = "IN")
  nt_lut  <- data.frame(cell_type = c("A", "C"), consensus_neurotransmitter = "gaba")
  dim_lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  g <- suppressMessages(amalgamate_nodes(
    edges = edges,
    amalgamation_groups = list("typo_group" = c("Y_typo")),
    full_edges = edges,
    dimorphism_lut = dim_lut, nt_lut = nt_lut, super_class_lut = sc_lut
  ))
  dim <- stats::setNames(igraph::V(g)$dimorphism, igraph::V(g)$name)

  expect_equal(dim[["typo_group"]], "unknown")
  expect_equal(dim[["Y"]], "Homologous")   # ungrouped, not in any LUT
})
