test_that(".mirror_bend flips sin only, for every handle", {
  expect_identical(.mirror_bend("0.5,-0.25,0.75"), "0.5,0.25,0.75")
  expect_identical(.mirror_bend("0.5,-0.25,0.75|1,0,0.2"), "0.5,0.25,0.75|1,0,0.2")
  expect_identical(.mirror_bend(""), "")
  expect_identical(.mirror_bend(.mirror_bend("0.3484113358511882,-0.9373417418692024,0.24790221506014984")),
                   "0.348411335851188,-0.937341741869202,0.24790221506015")
  expect_true(is.na(.mirror_bend("not a bend")))
  expect_true(is.na(.mirror_bend("1,2")))
})

test_that(".same_bend compares numerically", {
  expect_true(.same_bend("0.5,0.25,0.75", "0.50000000001,0.25,0.75"))
  expect_false(.same_bend("0.5,0.25,0.75", "0.5,-0.25,0.75"))
  expect_false(.same_bend("", "0.5,0.25,0.75"))
  expect_true(.same_bend("", ""))
  expect_false(.same_bend("0.5,0.25,0.75", "0.5,0.25,0.75|1,0,0.2"))
})

test_that(".same_value compares numbers numerically and colours ignoring case", {
  expect_identical(.same_value(c("90", "#aa00FF", "#000000"), c("90.0", "#AA00ff", "#FFFFFF")),
                   c(TRUE, TRUE, FALSE))
})

test_that(".node_twin_pairs pairs master nodes with their twins", {
  nodes <- data.frame(suid = c("1", "2", "3", "4"), name = c("A_L", "A_R", "B_L", "VUM"),
                      stringsAsFactors = FALSE)
  p <- .node_twin_pairs(nodes, "L", "_")
  expect_identical(p$a, "1")
  expect_identical(p$b, "2")
  expect_identical(.node_twin_pairs(nodes, "R", "_")$a, "2")
})

test_that(".edge_twin_pairs mirrors ipsilateral, contralateral and midline edges", {
  edges <- data.frame(
    suid = as.character(1:11),
    source = c("A_L", "A_R", "A_L", "A_R", "M",   "M",   "A_L", "A_R", "M", "B_L", "B_L"),
    target = c("B_L", "B_R", "B_R", "B_L", "A_L", "A_R", "M",   "M",   "N", "C_L", "C_L"),
    interaction = c(rep("x", 10), "x"),
    stringsAsFactors = FALSE
  )
  tw <- .edge_twin_pairs(edges, "L", "_")
  expect_identical(tw$pairs$a, c("1", "3", "5", "7"))
  expect_identical(tw$pairs$b, c("2", "4", "6", "8"))
  expect_identical(tw$pairs$a_name[2], "A_L -> B_R")
  expect_identical(tw$pairs$b_name[2], "A_R -> B_L")
  expect_identical(tw$duplicated, c("10", "11"))   # same source/target/interaction
  expect_length(tw$no_twin, 0)                     # M -> N is its own mirror

  # Right-to-left crossing edge: the master is its left-to-right twin
  e2 <- data.frame(suid = c("1", "2"), source = c("X_R", "X_L"), target = c("X_L", "X_R"),
                   interaction = "x", stringsAsFactors = FALSE)
  expect_identical(.edge_twin_pairs(e2, "L", "_")$pairs$a, "2")

  # An edge whose twin is missing
  e3 <- data.frame(suid = "1", source = "A_L", target = "B_L", interaction = "x", stringsAsFactors = FALSE)
  tw3 <- .edge_twin_pairs(e3, "L", "_")
  expect_identical(nrow(tw3$pairs), 0L)
  expect_identical(tw3$no_twin, "1")
  # Different interaction types aren't twins
  e4 <- data.frame(suid = c("1", "2"), source = c("A_L", "A_R"), target = c("B_L", "B_R"),
                   interaction = c("x", "y"), stringsAsFactors = FALSE)
  expect_identical(.edge_twin_pairs(e4, "L", "_")$no_twin, c("1", "2"))
})

test_that(".decide_copies with no saved record: edited side copied, master wins ties", {
  pairs <- data.frame(a = c("1", "3", "5", "7"), b = c("2", "4", "6", "8"),
                      a_name = c("A_L", "B_L", "C_L", "D_L"), b_name = c("A_R", "B_R", "C_R", "D_R"),
                      stringsAsFactors = FALSE)
  none <- rep(NA_character_, 4)
  d <- .decide_copies(pairs, va = c("a1", "b1", "c1", "d1"), vb = c("a2", "b2", "c2", "d2"),
                      ra = none, rb = none,
                      has_a = c(TRUE, FALSE, TRUE, FALSE), has_b = c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(d$set, c("2", "6", "3"))
  expect_identical(d$value, c("a1", "c1", "b2"))
  expect_identical(d$action, rep("set", 3))
  expect_match(d$reason[2], "master side wins")
  expect_identical(attr(d, "left_alone"), c(FALSE, FALSE, FALSE, TRUE))  # style difference
})

test_that(".decide_copies with a saved record: the side that changed is copied", {
  pairs <- data.frame(a = c("1", "3", "5"), b = c("2", "4", "6"),
                      a_name = c("A_L", "B_L", "C_L"), b_name = c("A_R", "B_R", "C_R"),
                      stringsAsFactors = FALSE)
  # A: only the R side changed since last run, though both have bypasses
  #    (the case that used to reset the R edit)
  # B: both changed -> master wins
  # C: L edit removed (now style value, no bypass) -> R's bypass is cleared
  d <- .decide_copies(pairs, va = c("x", "b_new", "style"), vb = c("a_new", "b_new2", "old"),
                      ra = c("x", "b_old", "old"), rb = c("x", "b_old", "old"),
                      has_a = c(TRUE, TRUE, FALSE), has_b = c(TRUE, TRUE, TRUE))
  expect_identical(d$set, c("4", "6", "1"))
  expect_identical(d$action, c("set", "clear", "set"))
  expect_identical(d$value, c("b_new", NA, "a_new"))
  expect_identical(d$reason, c("both changed since last run: master side wins",
                               "changed since last run", "changed since last run"))
  # Neither changed since last run but they differ (left alone last time): falls back
  d2 <- .decide_copies(pairs[1, ], va = "s1", vb = "s2", ra = "s1", rb = "s2",
                       has_a = FALSE, has_b = FALSE)
  expect_identical(nrow(d2), 0L)
  expect_true(attr(d2, "left_alone"))
})

test_that(".decide_copies mirrors bends on the way across and compares them numerically", {
  pairs <- data.frame(a = "1", b = "2", a_name = "A_L -> B_L", b_name = "A_R -> B_R",
                      stringsAsFactors = FALSE)
  d <- .decide_copies(pairs, va = "0.5,0.1,0.5", vb = "0.5,-0.25,0.75",
                      ra = "0.5000000001,0.1,0.5", rb = "0.5,-0.1,0.5",
                      has_a = TRUE, has_b = TRUE, transform = .mirror_bend, same = .same_bend)
  expect_identical(d$set, "1")
  expect_identical(d$value, "0.5,0.25,0.75")
  # straightened R edge with a record -> clear the L bend
  d2 <- .decide_copies(pairs, va = "0.5,0.1,0.5", vb = "", ra = "0.5,0.1,0.5", rb = "0.5,-0.1,0.5",
                       has_a = TRUE, has_b = FALSE, transform = .mirror_bend, same = .same_bend)
  expect_identical(d2$action, "clear")
  expect_identical(d2$set, "1")
})

test_that("records keep empty values distinct from missing ones", {
  expect_identical(.enc_record(c("", NA, "#FFF")), c("<none>", "<none>", "#FFF"))
  expect_identical(.dec_record(c("<none>", NA, "#FFF")), c("", NA, "#FFF"))
  expect_identical(.record_col("EDGE_BEND"), "mirror_last_EDGE_BEND")
})

test_that(".plan_bend_copy makes a true copy of shared edges and skips the rest", {
  src <- data.frame(suid = c("1", "2", "3", "4"), source = c("A", "A", "B", "C"),
                    target = c("B", "C", "C", "D"), interaction = "x",
                    bend = c("0.5,0.2,0.3", "", "0.1,0.1,0.1", "0.9,0,0.5"), stringsAsFactors = FALSE)
  tgt <- data.frame(suid = c("11", "12", "13", "15"), source = c("A", "A", "B", "E"),
                    target = c("B", "C", "C", "F"), interaction = "x",
                    bend = c("", "0.7,0.7,0.5", "0.1,0.1,0.1", "0.3,0.3,0.3"), stringsAsFactors = FALSE)
  p <- .plan_bend_copy(src, tgt)
  expect_identical(p$copy$suid, "11")            # straight in target, bent in source
  expect_identical(p$copy$value, "0.5,0.2,0.3")
  expect_identical(p$remove$suid, "12")          # bent in target, straight in source
  expect_identical(p$remove$name, "A -> C")
  expect_identical(p$unmatched, 1L)              # E -> F isn't in the source
  # nothing shared
  p2 <- .plan_bend_copy(src, tgt[4, ])
  expect_identical(nrow(p2$copy), 0L)
  expect_identical(nrow(p2$remove), 0L)
})
