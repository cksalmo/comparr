# All Cytoscape export functions require RCy3 and a live, running Cytoscape
# session, neither of which is available in a test environment. These tests
# only cover what's reachable without either: the requireNamespace("RCy3")
# guard on every exported function (only meaningful, and only run, when RCy3
# is NOT installed - if it IS installed, that guard test is skipped rather
# than risking a fall-through into a real RCy3 call), and the pure input
# validation in export_directional_graphs_to_cytoscape()/
# apply_basic_cytoscape_style() that runs before any RCy3 call is made.

rcy3_guard_test <- function(fn_name, call_expr) {
  test_that(paste0(fn_name, " errors clearly without RCy3 installed"), {
    testthat::skip_if(requireNamespace("RCy3", quietly = TRUE),
                      "RCy3 installed - skipping guard test")
    expect_error(eval(call_expr), "Package 'RCy3' is required")
  })
}

rcy3_guard_test("export_graph_to_cytoscape", quote(
  export_graph_to_cytoscape(igraph::make_empty_graph())
))

rcy3_guard_test("export_directional_graphs_to_cytoscape", quote(
  export_directional_graphs_to_cytoscape(
    list(directional_graphs = list(outward = igraph::make_empty_graph(),
                                    inward = igraph::make_empty_graph(),
                                    reciprocal = igraph::make_empty_graph())),
    coi = "x"
  )
))

rcy3_guard_test("apply_basic_cytoscape_style", quote(
  apply_basic_cytoscape_style(1L, "x")
))

rcy3_guard_test("apply_coordinate_mapping", quote(
  apply_coordinate_mapping("some_network")
))

rcy3_guard_test("scale_edge_width_cytoscape", quote(
  scale_edge_width_cytoscape(list(1L), "some_style")
))

rcy3_guard_test("apply_sc_comparison_style", quote(
  apply_sc_comparison_style(list(outward = 1L, inward = 2L, reciprocal = 3L), "x")
))

rcy3_guard_test("apply_layout_to_cytoscape", quote(
  apply_layout_to_cytoscape("some_network", matrix(numeric(0), ncol = 2))
))

rcy3_guard_test("build_shared_cytoscape_style", quote(
  build_shared_cytoscape_style("some_style")
))

rcy3_guard_test("apply_shared_cytoscape_style", quote(
  apply_shared_cytoscape_style(1L, "x", "some_style")
))

rcy3_guard_test("layer_cytoscape_style_preset", quote(
  layer_cytoscape_style_preset("some_style", base_style = "some_base_style")
))

test_that("export_directional_graphs_to_cytoscape rejects invalid arrow_mode", {
  expect_error(
    export_directional_graphs_to_cytoscape(list(), coi = "x", arrow_mode = "bogus"),
    "arrow_mode must be one of"
  )
})

test_that("export_directional_graphs_to_cytoscape requires nt_consensus for by_nt mode", {
  expect_error(
    export_directional_graphs_to_cytoscape(list(), coi = "x", arrow_mode = "by_nt"),
    "nt_consensus is required"
  )
})

test_that("apply_basic_cytoscape_style rejects invalid arrow_mode", {
  expect_error(
    apply_basic_cytoscape_style(1L, "x", arrow_mode = "bogus"),
    "arrow_mode must be one of"
  )
})

test_that("build_shared_cytoscape_style rejects invalid arrow_mode", {
  expect_error(
    build_shared_cytoscape_style("some_style", arrow_mode = "bogus"),
    "arrow_mode must be one of"
  )
})

test_that("export_directional_graphs_to_cytoscape rejects invalid style_preset", {
  expect_error(
    export_directional_graphs_to_cytoscape(list(), coi = "x", style_preset = "bogus"),
    "style_preset must be one of"
  )
})

rcy3_guard_test("get_cytoscape_layout", quote(get_cytoscape_layout()))

rcy3_guard_test("mirror_cytoscape_layout", quote(mirror_cytoscape_layout()))

test_that("mirror_cytoscape_layout checks master before needing RCy3 or Cytoscape", {
  expect_error(mirror_cytoscape_layout(master = "M"), "'arg' should be one of")
})

rcy3_guard_test("load_comparr_styles", quote(load_comparr_styles()))

rcy3_guard_test("mirror_cytoscape_node_styles", quote(mirror_cytoscape_node_styles()))
rcy3_guard_test("mirror_cytoscape_edge_bends", quote(mirror_cytoscape_edge_bends()))

test_that("mirror_cytoscape_node_styles checks arguments before needing RCy3 or Cytoscape", {
  expect_error(mirror_cytoscape_node_styles(master = "M"), "'arg' should be one of")
  expect_error(mirror_cytoscape_node_styles(properties = character(0)), "`properties` must be")
  expect_error(mirror_cytoscape_edge_bends(master = "M"), "'arg' should be one of")
})

rcy3_guard_test("copy_cytoscape_layout", quote(copy_cytoscape_layout("a", "b")))

test_that("copy_cytoscape_layout checks arguments before needing RCy3 or Cytoscape", {
  expect_error(copy_cytoscape_layout("a", "b", positions = FALSE, bends = FALSE), "Nothing to copy")
  expect_error(copy_cytoscape_layout("a", character(0)), "`to` must name")
  expect_error(copy_cytoscape_layout(c("a", "b"), "c"), "`from` must be one")
  expect_error(copy_cytoscape_layout("a", "b", remove_bends = NA), "`remove_bends` must be")
  expect_error(copy_cytoscape_layout("a", "b", node_styles = TRUE, node_properties = character(0)),
               "`node_properties` must be")
})

test_that("copy_cytoscape_layout saves the source's on-screen positions to its own x_coord/y_coord", {
  skip_if_not_installed("RCy3")
  # Fake Cytoscape: source net 1 with nodes A/B dragged to (-500, 10)/(-400, 20); target net 2.
  nodes <- list(`1` = data.frame(suid = c("11", "12"), name = c("A", "B"), stringsAsFactors = FALSE),
                `2` = data.frame(suid = c("21", "22"), name = c("A", "B"), stringsAsFactors = FALSE))
  no_edges <- data.frame(suid = character(0), source = character(0), target = character(0),
                         interaction = character(0), stringsAsFactors = FALSE)
  rendered <- list(NODE_X_LOCATION = c(`11` = -500, `12` = -400), NODE_Y_LOCATION = c(`11` = 10, `12` = 20))
  loads <- list()
  local_mocked_bindings(
    .cy_net_view = function(network) list(net = as.numeric(network), view = 0),
    .cy_elements = function(net) list(nodes = nodes[[as.character(net)]], edges = no_edges),
    .cy_rendered = function(nv, kind, prop) if (kind == "nodes") rendered[[prop]] else character(0),
    .cy_set_bypass = function(...) invisible(NULL)
  )
  local_mocked_bindings(
    getNetworkName = function(net, ...) paste0("net", net),
    loadTableData = function(data, ..., network) { loads[[length(loads) + 1]] <<- list(net = network, data = data); invisible(NULL) },
    .package = "RCy3"
  )

  utils::capture.output(copy_cytoscape_layout(1, 2, bends = FALSE))

  src_load <- Filter(function(l) l$net == 1, loads)
  expect_length(src_load, 1)
  expect_equal(src_load[[1]]$data$name, c("A", "B"))
  expect_equal(src_load[[1]]$data$x_coord, c(-500, -400))
  expect_equal(src_load[[1]]$data$y_coord, c(10, 20))
  tgt_load <- Filter(function(l) l$net == 2, loads)
  expect_equal(tgt_load[[1]]$data$x_coord, c(-500, -400))
})

test_that("copy_cytoscape_layout stops and explains when target bends would be removed, changing nothing", {
  skip_if_not_installed("RCy3")
  # Fake Cytoscape: edge A -> B is straight in source net 1 but bent in target net 2
  nodes <- data.frame(suid = c("11", "12"), name = c("A", "B"), stringsAsFactors = FALSE)
  edges <- list(`1` = data.frame(suid = "101", source = "A", target = "B", interaction = "",
                                 stringsAsFactors = FALSE),
                `2` = data.frame(suid = "201", source = "A", target = "B", interaction = "",
                                 stringsAsFactors = FALSE))
  bends <- list(`1` = c(`101` = ""), `2` = c(`201` = "0.5,0.5,0.5"))
  writes <- 0
  local_mocked_bindings(
    .cy_net_view = function(network) list(net = as.numeric(network), view = 0),
    .cy_elements = function(net) list(nodes = nodes, edges = edges[[as.character(net)]]),
    .cy_rendered = function(nv, kind, prop) {
      if (kind == "edges") bends[[as.character(nv$net)]] else c(`11` = 0, `12` = 0)
    },
    .cy_set_bypass = function(...) { writes <<- writes + 1; invisible(NULL) },
    .cy_clear_bypass = function(...) { writes <<- writes + 1; invisible(NULL) }
  )
  local_mocked_bindings(
    getNetworkName = function(net, ...) paste0("net", net),
    loadTableData = function(...) { writes <<- writes + 1; invisible(NULL) },
    .package = "RCy3"
  )

  err <- tryCatch(copy_cytoscape_layout(1, 2), error = function(e) conditionMessage(e))
  expect_match(err, "net2: A -> B", fixed = TRUE)
  expect_match(err, "Nothing was changed", fixed = TRUE)
  expect_match(err, "remove_bends = TRUE", fixed = TRUE)
  expect_match(err, "remove_bends = FALSE", fixed = TRUE)
  expect_match(err, "* OR * turn on the live user input option with ask = TRUE. That requires the copy_cytoscape_layout() call be run manually by itself.", fixed = TRUE)
  expect_equal(writes, 0)

  out <- NULL
  utils::capture.output(out <- copy_cytoscape_layout(1, 2, remove_bends = FALSE))
  expect_equal(out$bends_kept, 1)
  expect_equal(out$bends_removed, 0)
  utils::capture.output(out <- copy_cytoscape_layout(1, 2, remove_bends = TRUE))
  expect_equal(out$bends_removed, 1)
})

test_that("copy_cytoscape_layout(ask = TRUE) asks, and stops with the explanation when it gets no usable answer", {
  skip_if_not_installed("RCy3")
  nodes <- data.frame(suid = c("11", "12"), name = c("A", "B"), stringsAsFactors = FALSE)
  edges <- list(`1` = data.frame(suid = "101", source = "A", target = "B", interaction = "",
                                 stringsAsFactors = FALSE),
                `2` = data.frame(suid = "201", source = "A", target = "B", interaction = "",
                                 stringsAsFactors = FALSE))
  bends <- list(`1` = c(`101` = ""), `2` = c(`201` = "0.5,0.5,0.5"))
  writes <- 0
  can_ask <- TRUE
  reply <- function(q) TRUE
  local_mocked_bindings(
    .cy_net_view = function(network) list(net = as.numeric(network), view = 0),
    .cy_elements = function(net) list(nodes = nodes, edges = edges[[as.character(net)]]),
    .cy_rendered = function(nv, kind, prop) {
      if (kind == "edges") bends[[as.character(nv$net)]] else c(`11` = 0, `12` = 0)
    },
    .cy_set_bypass = function(...) { writes <<- writes + 1; invisible(NULL) },
    .cy_clear_bypass = function(...) { writes <<- writes + 1; invisible(NULL) },
    .can_ask = function() can_ask,
    .ask_yes_no = function(question) reply(question)
  )
  local_mocked_bindings(
    getNetworkName = function(net, ...) paste0("net", net),
    loadTableData = function(...) { writes <<- writes + 1; invisible(NULL) },
    .package = "RCy3"
  )

  # Answered yes / no
  out <- NULL
  utils::capture.output(out <- copy_cytoscape_layout(1, 2, ask = TRUE))
  expect_equal(out$bends_removed, 1)
  reply <- function(q) FALSE
  utils::capture.output(out <- copy_cytoscape_layout(1, 2, ask = TRUE))
  expect_equal(out$bends_kept, 1)

  # No usable answer (cancelled, or a queued line of code read as the answer)
  writes <- 0
  for (r in list(function(q) NA, function(q) stop("Unrecognized response"))) {
    reply <- r
    err <- NULL
    utils::capture.output(err <- tryCatch(copy_cytoscape_layout(1, 2, ask = TRUE),
                                          error = function(e) conditionMessage(e)))
    expect_match(err, "No usable answer", fixed = TRUE)
    expect_match(err, "remove_bends = TRUE", fixed = TRUE)
  }
  expect_equal(writes, 0)

  # Can't ask (not interactive): the same explanation, without the no-answer note
  can_ask <- FALSE
  err <- tryCatch(copy_cytoscape_layout(1, 2, ask = TRUE), error = function(e) conditionMessage(e))
  expect_match(err, "Nothing was changed", fixed = TRUE)
  expect_false(grepl("No usable answer", err, fixed = TRUE))
  expect_false(grepl("turn on the live user input", err, fixed = TRUE))   # already on
  expect_error(copy_cytoscape_layout(1, 2, ask = NA), "`ask` must be")
})
