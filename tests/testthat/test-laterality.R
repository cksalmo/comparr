no_midline <- data.frame(cell_type = character(0))

lat_neurons <- data.frame(
  root_id   = c("1", "2", "3", "4", "5", "6"),
  cell_type = c("DNa", "DNa", "INb", "INb", "VUM", "INc"),
  side      = c("left", "right", "left", "right", "left", "right")
)
lat_edges <- data.frame(
  pre   = c("1", "1", "2", "5", "1", "3"),
  post  = c("3", "4", "4", "3", "3", "6"),
  count = c(10, 2, 8, 5, 1, 4)
)

# ── side-name helpers ────────────────────────────────────────────────────────

test_that("side helpers read sides, base types and twins from node names", {
  n <- c("DNa_L", "DNa_R", "VUM", "INXXX968_f_L")
  expect_equal(.node_side(n), c("L", "R", "M", "L"))
  expect_equal(.base_name(n), c("DNa", "DNa", "VUM", "INXXX968_f"))
  expect_equal(.twin_name(n), c("DNa_R", "DNa_L", NA, "INXXX968_f_R"))
})

test_that("a missing midline table warns but doesn't stop", {
  expect_warning(lateralize_lut(data.frame(cell_type = "A")), "No `midline` table")
  expect_warning(lateralize_groups(list(g = "A")), "No `midline` table")
  expect_warning(suppressMessages(lateralize_type_edges(lat_edges, lat_neurons)), "No `midline` table")
})

test_that("a badly shaped midline table is an error", {
  expect_error(lateralize_lut(data.frame(cell_type = "A"), midline = data.frame(type = "A")),
               "must be a data frame with a `cell_type` column")
})

# ── lateralize_type_edges ────────────────────────────────────────────────────

test_that("lateralize_type_edges splits types by side and sums synapses", {
  e <- suppressMessages(lateralize_type_edges(lat_edges, lat_neurons,
                                              midline = data.frame(cell_type = "VUM")))
  e <- e[order(e$from, e$to), ]

  expect_equal(paste(e$from, e$to),
               c("DNa_L INb_L", "DNa_L INb_R", "DNa_R INb_R", "INb_L INc_R", "VUM INb_L"))
  expect_equal(e$synapses, c(11, 2, 8, 4, 5))
  expect_equal(e$laterality,
               c("ipsilateral", "contralateral", "ipsilateral", "contralateral", "midline"))
})

test_that("lateralize_type_edges reports one-sided cell types", {
  expect_message(
    e <- lateralize_type_edges(lat_edges, lat_neurons, midline = data.frame(cell_type = "VUM")),
    "1 cell type\\(s\\) have cells on one side only, e.g. INc")
  expect_equal(attr(e, "one_sided_types"), "INc")
})

test_that("lateralize_type_edges accepts other column names and L/R side codes", {
  neurons <- data.frame(id = c("1", "2"), type = c("A", "B"), soma_side = c("L", "r"))
  edges <- data.frame(source = "1", target = "2", w = 3)
  e <- suppressMessages(lateralize_type_edges(
    edges, neurons, midline = no_midline, pre_col = "source", post_col = "target",
    weight_col = "w", id_col = "id", type_col = "type", side_col = "soma_side"))
  expect_equal(c(e$from, e$to, e$laterality), c("A_L", "B_R", "contralateral"))
})

test_that("lateralize_type_edges drops unplaceable edges with a warning", {
  neurons <- data.frame(root_id = c("1", "2", "3"), cell_type = c("A", "B", "C"),
                        side = c("left", "right", "unknown"))
  edges <- data.frame(pre = c("1", "1", "9"), post = c("2", "3", "2"), count = c(5, 6, 7))
  expect_warning(
    expect_warning(
      e <- suppressMessages(lateralize_type_edges(edges, neurons, midline = no_midline)),
      "1 edge\\(s\\) \\(7 synapses\\) dropped: a partner's ID isn't in `neurons`"),
    "1 edge\\(s\\) \\(6 synapses\\) dropped: a partner has no usable side")
  expect_equal(nrow(e), 1)
})

test_that("lateralize_type_edges labels blank types 'untyped' and refuses ambiguous names", {
  neurons <- data.frame(root_id = c("1", "2"), cell_type = c(NA, "B"), side = c("left", "left"))
  e <- suppressMessages(lateralize_type_edges(data.frame(pre = "1", post = "2", count = 1),
                                              neurons, midline = no_midline))
  expect_equal(e$from, "untyped_L")

  clash <- data.frame(root_id = "1", cell_type = "X_L", side = "left")
  expect_error(lateralize_type_edges(data.frame(pre = "1", post = "1", count = 1), clash,
                                     midline = no_midline),
               "already end in '_L' or '_R'")
})

test_that("lateralize_type_edges checks its inputs", {
  expect_error(lateralize_type_edges(data.frame(a = 1), lat_neurons, midline = no_midline),
               "neuron_edges has no column")
  dup <- rbind(lat_neurons, lat_neurons[1, ])
  expect_error(lateralize_type_edges(lat_edges, dup, midline = no_midline), "duplicate root_id")
})

# ── lateralize_lut / lateralize_groups ───────────────────────────────────────

test_that("lateralize_lut duplicates rows per side and keeps midline types whole", {
  lut <- data.frame(cell_type = c("DNa", "VUM", NA), dimorphism = c("Dimorphic", "Homologous", "x"))
  out <- lateralize_lut(lut, midline = data.frame(cell_type = "VUM"))
  expect_setequal(out$cell_type, c("VUM", NA, "DNa_L", "DNa_R"))
  expect_equal(out$dimorphism[out$cell_type %in% "DNa_R"], "Dimorphic")
  expect_equal(nrow(out), 4)
})

test_that("lateralize_groups makes _L/_R groups and keeps midline members together", {
  groups <- list("Mixed" = c("A", "VUM"), "Mid only" = "VUM", "Plain" = c("B", "C"))
  expect_message(out <- lateralize_groups(groups, midline = data.frame(cell_type = "VUM")),
                 "Group 'Mixed' mixes midline and bilateral")
  expect_equal(out[["Mixed_L"]], "A_L")
  expect_equal(out[["Mixed_R"]], "A_R")
  expect_equal(out[["Mixed"]], "VUM")
  expect_equal(out[["Mid only"]], "VUM")
  expect_equal(out[["Plain_R"]], c("B_R", "C_R"))
  expect_false(any(c("Mid only_L", "Plain") %in% names(out)))
})

test_that("lateralize_groups validates its input", {
  expect_error(lateralize_groups(list("A"), midline = no_midline), "named list")
  expect_error(lateralize_groups(list(g_L = "A"), midline = no_midline), "group names already end")
})

# ── layout_symmetric / mirror_layout / apply_layout_table ────────────────────

sym_graph <- function() {
  g <- igraph::graph_from_data_frame(data.frame(
    from = c("DNa_L", "DNa_R", "DNa_L", "VUM", "DNb_L", "DNb_R"),
    to   = c("MNb_L", "MNb_R", "MNb_R", "MNb_L", "MNb_L", "MNb_R")))
  igraph::V(g)$super_class <- ifelse(startsWith(igraph::V(g)$name, "DN"), "DN",
                                ifelse(igraph::V(g)$name == "VUM", "IN", "MN"))
  g
}

test_that("layout_symmetric mirrors left and right and puts midline on the axis", {
  lay <- layout_symmetric(sym_graph())
  pos <- function(n) unlist(lay[lay$name == n, c("x", "y")])

  for (b in c("DNa", "DNb", "MNb")) {
    l <- pos(paste0(b, "_L")); r <- pos(paste0(b, "_R"))
    expect_lt(l[["x"]], 0)
    expect_equal(r[["x"]], -l[["x"]])
    expect_equal(r[["y"]], l[["y"]])
  }
  expect_equal(pos("VUM")[["x"]], 0)
  # layers top to bottom: DN, IN, MN (y grows downwards, as in Cytoscape)
  expect_true(pos("DNa_L")[["y"]] < pos("VUM")[["y"]] && pos("VUM")[["y"]] < pos("MNb_L")[["y"]])
  # two DN pairs in one layer don't overlap
  expect_false(pos("DNa_L")[["x"]] == pos("DNb_L")[["x"]])
})

test_that("layout_symmetric puts unknown layers at the bottom and warns without the attribute", {
  g <- sym_graph()
  igraph::V(g)$super_class[igraph::V(g)$name == "VUM"] <- "Other"
  lay <- layout_symmetric(g)
  expect_equal(lay$y[lay$name == "VUM"], max(lay$y))

  g2 <- igraph::delete_vertex_attr(g, "super_class")
  expect_warning(lay2 <- layout_symmetric(g2), "no 'super_class' vertex attribute")
  expect_equal(length(unique(lay2$y[lay2$name != "VUM"])), 1)
})

test_that("mirror_layout copies the master side onto twins", {
  lay <- data.frame(name = c("DNa_L", "DNa_R", "VUM", "Solo_R"),
                    x = c(-150, 90, 12, 40), y = c(10, 40, 300, 5))
  m <- mirror_layout(lay)
  expect_equal(m$x, c(-150, 150, 0, 40))
  expect_equal(m$y, c(10, 10, 300, 5))

  m_r <- mirror_layout(lay, master = "R", axis = 10)
  expect_equal(m_r$x[1:3], c(-70, 90, 10))
  expect_equal(m_r$y[1], 40)

  expect_error(mirror_layout(data.frame(name = "a")), "columns name, x, y")
  expect_error(mirror_layout(lay, master = "M"))
})

test_that("apply_layout_table sets x_coord/y_coord by name and warns about gaps", {
  g <- igraph::graph_from_data_frame(data.frame(from = c("A_L", "A_R"), to = c("B", "B")))
  lay <- data.frame(name = c("B", "A_L", "A_R"), x = c(0, -100, 100), y = c(250, 0, 0))
  g2 <- apply_layout_table(g, lay)
  expect_equal(igraph::V(g2)$x_coord, c(-100, 100, 0))
  expect_equal(igraph::V(g2)$y_coord, c(0, 0, 250))

  expect_warning(apply_layout_table(g, lay[-1, ]), "1 node\\(s\\) have no position in `layout`")
  expect_error(apply_layout_table(g, rbind(lay, lay[1, ])), "duplicate node names")
})

# ── end to end ───────────────────────────────────────────────────────────────

test_that("lateralised graphs work with the existing attribute, amalgamation and subtraction functions", {
  mid <- data.frame(cell_type = "VUM")
  neurons <- data.frame(root_id = as.character(1:8),
                        cell_type = c("DNa", "DNa", "IN1", "IN1", "IN2", "IN2", "MNx", "MNx"),
                        side = rep(c("left", "right"), 4))
  edges_f <- data.frame(pre = c("1", "2", "3", "4", "5", "6"), post = c("3", "4", "7", "8", "7", "8"),
                        count = c(10, 10, 6, 6, 4, 4))
  edges_m <- data.frame(pre = c("1", "2", "3", "4", "5"), post = c("3", "4", "7", "8", "7"),
                        count = c(10, 12, 6, 2, 9))
  full_f <- suppressMessages(lateralize_type_edges(edges_f, neurons, midline = mid))
  full_m <- suppressMessages(lateralize_type_edges(edges_m, neurons, midline = mid))

  lut <- data.frame(cell_type = c("DNa", "IN1", "IN2", "MNx"),
                    dimorphism = "Homologous", super_class = c("DN", "IN", "IN", "MN"),
                    consensus_neurotransmitter = c("acetylcholine", "gaba", "gaba", "acetylcholine"))
  lut_lat <- lateralize_lut(lut, midline = mid)
  groups <- lateralize_groups(list("INs" = c("IN1", "IN2")), midline = mid)

  amalgamate <- function(full) {
    suppressMessages(amalgamate_nodes(full, groups, full, lut_lat, lut_lat, lut_lat))
  }
  g_f <- amalgamate(full_f)
  g_m <- amalgamate(full_m)

  expect_setequal(igraph::V(g_f)$name, c("DNa_L", "DNa_R", "INs_L", "INs_R", "MNx_L", "MNx_R"))
  expect_equal(igraph::V(g_f)$super_class[igraph::V(g_f)$name == "INs_R"], "IN")
  expect_equal(igraph::V(g_f)$nt[igraph::V(g_f)$name == "MNx_L"], "acetylcholine")

  g_diff <- subtract_graphs(g_m, g_f, labels = c("m", "f"))
  lay <- layout_symmetric(g_diff)
  g_diff <- apply_layout_table(g_diff, lay)

  x <- stats::setNames(igraph::V(g_diff)$x_coord, igraph::V(g_diff)$name)
  expect_equal(unname(x["INs_R"]), -unname(x["INs_L"]))
  expect_false(anyNA(x))

  # the same table positions the single-sex graphs identically
  g_f <- apply_layout_table(g_f, lay)
  expect_equal(igraph::V(g_f)$x_coord[igraph::V(g_f)$name == "DNa_L"], unname(x["DNa_L"]))
})
