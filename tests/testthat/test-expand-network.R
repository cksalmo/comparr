test_that("expand_network_multilevel_downstream expands through hops and tracks levels", {
  edges <- data.frame(
    From = c("seed", "seed", "A", "B", "C"),
    To   = c("A", "B", "C", "C", "D"),
    synapses = c(80, 20, 50, 50, 100)
  )

  result <- expand_network_multilevel_downstream(
    "seed", edges,
    primary_threshold = 10, secondary_threshold = 10, tertiary_threshold = 10,
    print_summary = FALSE
  )

  expect_true(all(c("edges", "nodes", "summary_all", "summary_multilevel") %in% names(result)))
  expect_true("percent_output" %in% names(result$edges))
  expect_true("C" %in% result$nodes$To)
  # C is reached both as a Primary target (from A/B) and would be reachable
  # again at Secondary level were it not already visited - at minimum it
  # should show Primary = TRUE since seed->A->C and seed->B->C both exist
  # at/above threshold via the primary expansion's targets.
  expect_true(any(result$nodes$Primary))
})

test_that("expand_network_multilevel_upstream expands through hops and tracks levels", {
  edges <- data.frame(
    From = c("A", "B", "C", "C", "D"),
    To   = c("seed", "seed", "A", "B", "C"),
    synapses = c(80, 20, 50, 50, 100)
  )

  result <- expand_network_multilevel_upstream(
    "seed", edges,
    primary_threshold = 10, secondary_threshold = 10, tertiary_threshold = 10,
    print_summary = FALSE
  )

  expect_true("percent_input" %in% names(result$edges))
  expect_true("C" %in% result$nodes$From)
  expect_true(any(result$nodes$Primary))
})

test_that("expand_network_multilevel_downstream respects the threshold", {
  edges <- data.frame(
    From = c("seed", "seed"),
    To   = c("A", "B"),
    synapses = c(95, 5)
  )

  result <- expand_network_multilevel_downstream(
    "seed", edges,
    primary_threshold = 50, secondary_threshold = 50, tertiary_threshold = 50,
    print_summary = FALSE
  )

  expect_true("A" %in% result$edges$to)
  expect_false("B" %in% result$edges$to)
})
