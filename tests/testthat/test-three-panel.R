three_panel_fixture <- function() {
  female_edges <- data.frame(from = c("hub", "n1", "shared1"), to = c("n1", "hub", "hub"), synapses = c(10, 5, 4))
  male_edges <- data.frame(from = c("hub", "n2", "shared1"), to = c("n2", "hub", "hub"), synapses = c(8, 4, 3))
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))
  list(female_edges = female_edges, male_edges = male_edges, lut = lut)
}

test_that("run_three_panel_comparison runs end-to-end without a graphics device", {
  fx <- three_panel_fixture()

  result <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE
  )

  expect_true(igraph::is_igraph(result$graph))
  expect_true(all(c("outward", "inward", "reciprocal") %in% names(result$directional_graphs)))
  expect_true(all(c("hubF", "hubM") %in% igraph::V(result$graph)$name))
  expect_true("percent_output" %in% names(result$edge_list) || "weight" %in% names(result$edge_list))
})

test_that("run_three_panel_comparison's plotting codepath runs without error", {
  fx <- three_panel_fixture()

  pdf_path <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_path)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_no_error(
    run_three_panel_comparison(
      "hub", fx$female_edges, fx$male_edges, fx$lut,
      plot_threshold_pct = 0, check_plot_in_r = TRUE, save_pdf = FALSE
    )
  )
})

test_that("hold_out excludes specified cell types without changing other nodes' percentages", {
  fx <- three_panel_fixture()

  full <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE
  )
  held_out <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE,
    hold_out = "n1"
  )

  # n1 is gone from the held-out graph, but every other node survives
  expect_false("n1" %in% igraph::V(held_out$graph)$name)
  expect_true("n2" %in% igraph::V(held_out$graph)$name)
  expect_true(all(igraph::V(held_out$graph)$name %in% igraph::V(full$graph)$name))

  # shared1->hub's weight (percent_input, computed before hold_out is applied)
  # is identical with or without n1 held out - n1's synapses are still
  # counted in hub's percent-input denominator either way.
  # NOTE: edge_list's "from"/"to" columns are relabeled versions of the
  # original "to"/"from" (see the NOTE in run_three_panel_comparison.R) - so
  # the shared1->hub edge is found via to == "shared1" & from == "hub".
  full_weight <- full$edge_list$weight[full$edge_list$to == "shared1" & full$edge_list$from == "hub" & full$edge_list$group == "female"]
  held_weight <- held_out$edge_list$weight[held_out$edge_list$to == "shared1" & held_out$edge_list$from == "hub" & held_out$edge_list$group == "female"]
  expect_equal(held_weight, full_weight)
})

test_that("run_three_panel_comparison_batch returns real per-COI results, not just an error log", {
  fx <- three_panel_fixture()

  batch <- run_three_panel_comparison_batch(
    c("hub"), fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0
  )

  expect_true("hub" %in% names(batch$results))
  expect_true(igraph::is_igraph(batch$results$hub$graph))
  expect_equal(length(batch$errors), 0)
})

test_that("run_three_panel_comparison_batch passes hold_out through to each COI", {
  fx <- three_panel_fixture()

  batch <- run_three_panel_comparison_batch(
    c("hub"), fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, hold_out = "n1"
  )

  expect_false("n1" %in% igraph::V(batch$results$hub$graph)$name)
  expect_true("n2" %in% igraph::V(batch$results$hub$graph)$name)
})

test_that("run_three_panel_comparison_batch catches and logs errors without propagating them", {
  bad_edges <- data.frame(wrong_col1 = 1:3, wrong_col2 = 4:6)
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  batch <- run_three_panel_comparison_batch(
    c("hub"), bad_edges, bad_edges, lut, plot_threshold_pct = 0
  )

  expect_equal(length(batch$results), 0)
  expect_equal(length(batch$errors), 1)
  expect_true("hub" %in% names(batch$errors))
})

nt_fixture <- function() {
  fx <- three_panel_fixture()
  fx$nt <- data.frame(cell_type = c("hub", "n1", "n2", "shared1"),
                      consensus_neurotransmitter = c("acetylcholine", "gaba", "serotonin", "unclear"))
  fx
}

test_that(".color_r_edges maps NT groups, ignoring case, with unknown as the fallback", {
  cols <- comparr:::.color_r_edges(c("GABA", "glutamate", "acetylcholine", "dopamine",
                                        "unknown", NA, "", "something_else"))
  expect_equal(cols, c("#000000", "#000000", "#029902", "#737373",
                       "#BFBFBF", "#BFBFBF", "#BFBFBF", "#BFBFBF"))
})

test_that(".add_hub_nt sets hub nodes and their outgoing edges, preferring per-hub tables", {
  g <- igraph::graph_from_data_frame(data.frame(from = c("hubF", "hubM", "n1"),
                                                to = c("n1", "n1", "hubF")))
  general <- data.frame(cell_type = "hub", consensus_neurotransmitter = "gaba")
  male <- data.frame(cell_type = "hub", consensus_neurotransmitter = "acetylcholine")

  out <- comparr:::.add_hub_nt(g, "hub", nt_consensus = general, nt_consensus_male = male)

  expect_equal(igraph::V(out)$nt[match(c("hubF", "hubM"), igraph::V(out)$name)],
               c("gaba", "acetylcholine"))
  expect_equal(igraph::E(out)$nt[1:2], c("gaba", "acetylcholine"))
  expect_true(is.na(igraph::E(out)$nt[3]))
})

test_that(".add_hub_nt leaves hubs unchanged when coi is missing or ambiguous", {
  g <- igraph::graph_from_data_frame(data.frame(from = "hubF", to = "n1"))

  missing <- comparr:::.add_hub_nt(g, "hub", data.frame(cell_type = "other",
                                                          consensus_neurotransmitter = "gaba"))
  expect_null(igraph::V(missing)$nt)

  ambiguous <- data.frame(cell_type = c("hub", "hub"),
                          consensus_neurotransmitter = c("gaba", "glutamate"))
  expect_message(out <- comparr:::.add_hub_nt(g, "hub", ambiguous), "several NT values")
  expect_null(igraph::V(out)$nt)
})

test_that("run_three_panel_comparison colours edges by NT only when nt_consensus is given", {
  fx <- nt_fixture()

  with_nt <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE,
    nt_consensus = fx$nt
  )
  g <- with_nt$graph
  expect_equal(igraph::E(g)$color_r_edges, comparr:::.color_r_edges(igraph::E(g)$nt))
  from_nodes <- igraph::ends(g, igraph::E(g))[, 1]
  expect_true(all(igraph::E(g)$nt[from_nodes %in% c("hubF", "hubM")] == "acetylcholine"))
  expect_true("color_r_edges" %in% igraph::edge_attr_names(with_nt$directional_graphs$inward))

  without_nt <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE
  )
  expect_false(any(c("nt", "color_r_edges") %in% igraph::edge_attr_names(without_nt$graph)))
})

test_that("run_three_panel_comparison draws the NT-coloured plot without error", {
  fx <- nt_fixture()

  pdf_path <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_path, width = 21, height = 7)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_no_error(
    run_three_panel_comparison(
      "hub", fx$female_edges, fx$male_edges, fx$lut,
      plot_threshold_pct = 0, check_plot_in_r = TRUE, save_pdf = FALSE,
      nt_consensus = fx$nt
    )
  )
})

test_that("a plot window too small to draw in gives a warning, not an error", {
  fx <- three_panel_fixture()

  pdf_path <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_path, width = 1, height = 1)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_warning(
    result <- run_three_panel_comparison(
      "hub", fx$female_edges, fx$male_edges, fx$lut,
      plot_threshold_pct = 0, check_plot_in_r = TRUE, save_pdf = FALSE
    ),
    "Plot window too small"
  )
  expect_true(igraph::is_igraph(result$graph))
})

test_that("hub nodes carry the coi's own dimorphism in every panel", {
  fx <- three_panel_fixture()
  lut <- data.frame(cell_type = "hub", dimorphism = "Dimorphic")

  result <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE
  )

  for (panel in c("outward", "inward", "reciprocal")) {
    g <- result$directional_graphs[[panel]]
    hubs <- igraph::V(g)$name %in% c("hubF", "hubM")
    expect_true(any(hubs), info = panel)
    expect_equal(unique(igraph::V(g)$dimorphism[hubs]), "Dimorphic", info = panel)
    expect_equal(unique(igraph::V(g)$color[hubs]), "#ff44ff", info = panel)
  }
})

test_that("a coi missing from the dimorphism table gives Homologous hubs", {
  fx <- three_panel_fixture()

  result <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE
  )

  g <- result$directional_graphs$inward
  expect_equal(unique(igraph::V(g)$dimorphism[igraph::V(g)$name %in% c("hubF", "hubM")]), "Homologous")
})

test_that("a Sex Specific coi stops with an explanatory error", {
  fx <- three_panel_fixture()
  for (category in c("Sex Specific", "Known Sex Specific")) {
    lut <- data.frame(cell_type = "hub", dimorphism = category)
    expect_error(
      run_three_panel_comparison("hub", fx$female_edges, fx$male_edges, lut,
                                 check_plot_in_r = FALSE, save_pdf = FALSE),
      "Sex Specific hub node detected", info = category
    )
  }
})

test_that("an edgeless panel is reduced to its hubs", {
  # hub has no reciprocal partners, and its only outward partner is below threshold
  # (hub -> x is 1 of x's 100 input synapses, i.e. 1%)
  female_edges <- data.frame(from = c("hub", "z", "a", "a"), to = c("x", "x", "hub", "b"), synapses = c(1, 99, 50, 49))
  male_edges <- data.frame(from = c("a", "a"), to = c("hub", "b"), synapses = c(50, 50))
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  result <- expect_no_warning(run_three_panel_comparison(
    "hub", female_edges, male_edges, lut, plot_threshold_pct = 5, check_plot_in_r = FALSE, save_pdf = FALSE
  ))

  expect_equal(igraph::ecount(result$directional_graphs$reciprocal), 0)
  expect_setequal(igraph::V(result$directional_graphs$reciprocal)$name, c("hubF", "hubM"))
  expect_equal(igraph::ecount(result$directional_graphs$outward), 0)
  expect_true(all(igraph::V(result$directional_graphs$outward)$name %in% c("hubF", "hubM")))
})

test_that("blank and missing cell types both become 'untyped'", {
  female_edges <- data.frame(from = c("", NA, "a"), to = c("hub", "hub", "hub"), synapses = c(10, 5, 20))
  male_edges <- data.frame(from = c("", "a"), to = c("hub", "hub"), synapses = c(8, 20))
  lut <- data.frame(cell_type = character(0), dimorphism = character(0))

  result <- run_three_panel_comparison("hub", female_edges, male_edges, lut, plot_threshold_pct = 0,
                                       check_plot_in_r = FALSE, save_pdf = FALSE)
  nodes <- igraph::V(result$graph)$name
  expect_false("" %in% nodes)
  expect_true("untyped" %in% nodes)

  held <- run_three_panel_comparison("hub", female_edges, male_edges, lut, plot_threshold_pct = 0, hold_out = "untyped",
                                     check_plot_in_r = FALSE, save_pdf = FALSE)
  expect_false("untyped" %in% igraph::V(held$graph)$name)
})

test_that("edges record their dataset in group; nodes get no group attribute", {
  fx <- three_panel_fixture()
  result <- run_three_panel_comparison(
    "hub", fx$female_edges, fx$male_edges, fx$lut,
    plot_threshold_pct = 0, check_plot_in_r = FALSE, save_pdf = FALSE
  )
  expect_null(igraph::vertex_attr(result$graph, "group"))
  expect_setequal(unique(igraph::E(result$graph)$group), c("female", "male"))
  hub_f_edges <- igraph::E(result$graph)[.inc("hubF")]
  expect_true(all(hub_f_edges$group == "female"))
})
