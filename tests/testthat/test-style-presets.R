presets <- c("fly_circuits_shapes", "fly_circuits_shapes_wide",
             "fly_circuits_circles_female", "fly_circuits_circles_male",
             "fly_circuits_comparative", "fly_circuits_comparative_output",
             "fly_circuits_comparative_shapes", "fly_circuits_comparative_output_shapes",
             "fly_circuits_circles_female_output", "fly_circuits_circles_male_output")

style_file <- function() system.file("extdata", "comparr_styles.xml", package = "comparr")

test_that("comparr_style_names lists the shipped presets", {
  expect_identical(comparr_style_names(), presets)
})

test_that("comparr_style_names errors on a missing or non-style file", {
  expect_error(comparr_style_names(tempfile(fileext = ".xml")), "Style file not found")
  f <- tempfile(fileext = ".xml")
  writeLines("<vizmap></vizmap>", f)
  expect_error(comparr_style_names(f), "No styles found")
})

test_that("load_comparr_styles checks the file before needing RCy3 or Cytoscape", {
  expect_error(load_comparr_styles(file = tempfile(fileext = ".xml")), "Style file not found")
})

test_that("shipped presets have no mappings on the old 'class' column", {
  xml <- readLines(style_file(), warn = FALSE)
  expect_false(any(grepl('attributeName="class"', xml)))
})

test_that("every preset gives each neurotransmitter the agreed arrow shape", {
  xml <- paste(readLines(style_file(), warn = FALSE), collapse = "\n")
  styles <- strsplit(xml, "<visualStyle ", fixed = TRUE)[[1]][-1]
  expect_length(styles, length(presets))
  expected <- c(gaba = "T", glutamate = "T", histamine = "T", acetylcholine = "DELTA",
                serotonin = "OPEN_HALF_CIRCLE", octopamine = "OPEN_HALF_CIRCLE",
                dopamine = "OPEN_HALF_CIRCLE", tyramine = "OPEN_HALF_CIRCLE",
                unknown = "CIRCLE", nt_unknown = "CIRCLE", unclear = "CIRCLE", nt_unclear = "CIRCLE")
  for (s in styles) {
    arrow <- regmatches(s, regexpr('(?s)name="EDGE_TARGET_ARROW_SHAPE">.*?</visualProperty>', s, perl = TRUE))
    for (nt in names(expected)) {
      expect_match(arrow, sprintf('attributeValue="%s" value="%s"', nt, expected[[nt]]), fixed = TRUE)
    }
  }
})

test_that("every preset fills unknown, blank and missing values white", {
  xml <- paste(readLines(style_file(), warn = FALSE), collapse = "\n")
  styles <- strsplit(xml, "<visualStyle ", fixed = TRUE)[[1]][-1]
  for (s in styles) {
    fill <- regmatches(s, regexpr('(?s)<visualProperty default="[^"]*" name="NODE_FILL_COLOR">.*?</visualProperty>',
                                  s, perl = TRUE))
    expect_match(fill, 'default="#FFFFFF"', fixed = TRUE)
    expect_match(fill, 'attributeValue="unknown" value="#FFFFFF"', fixed = TRUE)
    expect_match(fill, 'attributeValue="" value="#FFFFFF"', fixed = TRUE)
  }
})
