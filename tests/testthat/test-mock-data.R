test_that("mock cell-type edges are the neuron-level edges summed by type", {
  for (sex in c("f", "m")) {
    neurons <- get(paste0("mock_neurons_", sex))
    edges <- get(paste0("mock_edges_", sex))
    type_edges <- get(paste0("mock_type_edges_", sex))
    from <- neurons$cell_type[match(edges$pre, neurons$root_id)]
    to <- neurons$cell_type[match(edges$post, neurons$root_id)]
    summed <- stats::aggregate(list(synapses = edges$count), list(from = from, to = to), sum)
    merged <- merge(summed, type_edges, by = c("from", "to"), all = TRUE)
    expect_equal(merged$synapses.x, merged$synapses.y)
  }
})

test_that("mock sex-specific types exist in one dataset only, and match the table", {
  expect_false(any(grepl("_M$", mock_neurons_f$cell_type)))
  expect_false(any(grepl("_F$", mock_neurons_m$cell_type)))
  sex_specific <- grepl("_(F|M)$", mock_dimorphism_LUT$cell_type)
  expect_equal(mock_dimorphism_LUT$dimorphism,
               ifelse(sex_specific, "Sex Specific", "Dimorphic"))
  expect_setequal(mock_dimorphism_LUT$cell_type[!sex_specific], c("IN_l", "IN_m"))
})

test_that("every mock cell type gets its super_class from its name", {
  types <- data.frame(cell_type = unique(c(mock_neurons_f$cell_type, mock_neurons_m$cell_type)))
  classified <- add_attributes(types, mock_dimorphism_LUT)
  expect_false(any(classified$super_class == "Other"))
  expect_setequal(mock_nt_LUT$cell_type, types$cell_type)
})

test_that("the mock hub gives non-empty spoke panels", {
  result <- run_three_panel_comparison("IN_a", mock_type_edges_f, mock_type_edges_m,
                                       mock_dimorphism_LUT, plot_threshold_pct = 1,
                                       nt_consensus = mock_nt_LUT,
                                       check_plot_in_r = FALSE, save_pdf = FALSE)
  for (panel in c("outward", "inward", "reciprocal")) {
    expect_gt(igraph::ecount(result$directional_graphs[[panel]]), 5)
  }
})

test_that("the mock data lateralises with the midline type kept whole", {
  lat <- lateralize_type_edges(mock_edges_f, mock_neurons_f, midline = mock_midline)
  expect_setequal(unique(lat$laterality), c("ipsilateral", "contralateral", "midline"))
  expect_length(attr(lat, "one_sided_types"), 0)
  expect_true("IN_r" %in% c(lat$from, lat$to))
})
