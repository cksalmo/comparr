threshold_group_fixture <- function() {
  data.frame(
    From = c("DNa01", "DNa01", "INx01", "INx02", "AN05", "MNb01",
             "group_a", "group_a", "group_b", "group_b"),
    To   = c("group_a", "group_b", "group_a", "group_a", "group_b", "group_b",
             "DNc02", "INy01", "MNz03", "ANq04"),
    synapses = c(90, 40, 10, 3, 45, 55, 80, 20, 60, 15)
  )
}

test_that("all_inputs_above_threshold_group computes pct_of_input correctly", {
  edges <- threshold_group_fixture()

  result <- all_inputs_above_threshold_group(edges, nodes = c("group_a", "group_b"), threshold = 20)

  # total input to group_a = 90 + 10 + 3 = 103; DNa01's share = 90/103*100
  dn_row <- result$edges_with_pct[result$edges_with_pct$From == "DNa01" & result$edges_with_pct$To == "group_a", ]
  expect_equal(dn_row$pct_of_input, 90 / 103 * 100)

  # DN class: DNa01 passes threshold=20 for both group_a (87%) and group_b (29%)
  expect_equal(nrow(result$by_class$DN), 2)
  expect_setequal(result$by_class$DN$To, c("group_a", "group_b"))

  # IN class: both INx01 (9.7%) and INx02 (2.9%) fall below threshold=20
  expect_equal(nrow(result$by_class$IN), 0)

  # summary for DN: one row (DNa01), listing both targets
  expect_equal(nrow(result$summaries$DN), 1)
  expect_equal(result$summaries$DN$From, "DNa01")
  expect_equal(result$summaries$DN$num_targets, 2)
})

test_that("all_outputs_above_threshold_group computes pct_of_output correctly (bug 2 fixed)", {
  edges <- threshold_group_fixture()

  # nodes is now a required parameter (bug 1 fixed - no longer relies on an
  # undefined global `nodes` object existing in the caller's environment)
  result <- all_outputs_above_threshold_group(edges, nodes = c("group_a", "group_b"), threshold = 20)

  # total output from group_a = 80 + 20 = 100; group_a -> DNc02 share = 80/100*100
  dn_row <- result$edges_with_pct[result$edges_with_pct$From == "group_a" & result$edges_with_pct$To == "DNc02", ]
  expect_equal(dn_row$pct_of_output, 80)

  expect_equal(nrow(result$by_class$DN), 1)
  expect_equal(nrow(result$by_class$IN), 1)
  expect_equal(nrow(result$by_class$MN), 1)
  expect_equal(nrow(result$by_class$AN), 1)

  # This is the specific bug-2 check: the original script's summary computed
  # max()/mean() on a nonexistent `pct_of_input` column for this direction.
  # Confirm the summary is based on the correct pct_of_output values instead.
  mn_summary <- result$summaries$MN
  expect_equal(mn_summary$max_pct, 80)  # group_b -> MNz03 is 60/75*100 = 80%
  expect_equal(mn_summary$To, "MNz03")
})

test_that("class_prefixes can be overridden", {
  edges <- threshold_group_fixture()

  result <- all_inputs_above_threshold_group(
    edges, nodes = "group_a", threshold = 5, class_prefixes = c("DN", "IN")
  )

  expect_equal(names(result$by_class), c("DN", "IN"))
  expect_equal(nrow(result$by_class$IN), 1)  # only INx01 (9.7%) clears threshold=5
})
