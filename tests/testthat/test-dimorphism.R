test_that("update_dimorphism_LUT applies overrides and adds missing cell types", {
  lut <- data.frame(cell_type = c("A", "B"), dimorphism = c("Homologous", "Homologous"))

  result <- update_dimorphism_LUT(
    lut,
    dimorphism_overrides = list("Sex Specific" = "A", "Dimorphic" = "C")
  )

  expect_equal(result$dimorphism[result$cell_type == "A"], "Sex Specific")
  expect_equal(result$dimorphism[result$cell_type == "B"], "Homologous")
  expect_true("C" %in% result$cell_type)
  expect_equal(result$dimorphism[result$cell_type == "C"], "Dimorphic")
})

test_that("update_dimorphism_LUT drops homologues when requested", {
  lut <- data.frame(cell_type = c("A", "B"), dimorphism = c("Homologous", "Homologous"))

  result <- update_dimorphism_LUT(
    lut,
    dimorphism_overrides = list("Homologous" = "A"),
    drop_homologues = TRUE
  )

  expect_false("A" %in% result$cell_type)
  expect_true("B" %in% result$cell_type)
})

test_that("update_dimorphism_LUT with no updates returns the table unchanged", {
  lut <- data.frame(cell_type = c("DNp13", "A"), dimorphism = c("Homologous", "Dimorphic"))

  expect_identical(update_dimorphism_LUT(lut), lut)
  expect_identical(update_dimorphism_LUT(lut, dimorphism_overrides = list()), lut)
})

test_that("update_dimorphism_LUT stops on a cell type listed under two categories", {
  lut <- data.frame(cell_type = "A", dimorphism = "Homologous")

  expect_error(
    update_dimorphism_LUT(lut, dimorphism_overrides = list("Dimorphic" = c("A", "B"), "Sex Specific" = "A")),
    "A \\(Dimorphic and Sex Specific\\)"
  )
  expect_error(update_dimorphism_LUT(lut, dimorphism_overrides = list("A")), "named list")
})

test_that("update_dimorphism_LUT keeps Homologous rows when drop_homologues = FALSE", {
  lut <- data.frame(cell_type = "A", dimorphism = "Dimorphic")

  result <- update_dimorphism_LUT(lut, dimorphism_overrides = list("Homologous" = c("A", "B")),
                                  drop_homologues = FALSE)

  expect_equal(result$dimorphism[match(c("A", "B"), result$cell_type)], c("Homologous", "Homologous"))
})

test_that("add_attributes uses the table as given, with no built-in changes", {
  lut <- data.frame(cell_type = "ab-PDF", dimorphism = "Homologous")
  df <- data.frame(cell_type = c("ab-PDF", "DNp13"))

  out <- add_attributes(df, lut)

  expect_equal(out$dimorphism, c("Homologous", "Homologous"))
})

test_that("add_attributes stops on a cell type with conflicting dimorphism values", {
  lut <- data.frame(cell_type = c("A", "A", "B"), dimorphism = c("Dimorphic", "Sex Specific", "Dimorphic"))

  expect_error(add_attributes(data.frame(cell_type = "B"), lut), "A \\(Dimorphic / Sex Specific\\)")
  # duplicated rows that agree are fine
  ok <- data.frame(cell_type = c("A", "A"), dimorphism = c("Dimorphic", "Dimorphic"))
  expect_equal(add_attributes(data.frame(cell_type = "A"), ok)$dimorphism, "Dimorphic")
})
