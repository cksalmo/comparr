# Builds inst/extdata/comparr_styles.xml, the Cytoscape style presets that
# load_comparr_styles() imports.
#
# Why a file and not R code: building a style through RCy3 takes one HTTP
# request per default or mapping (dozens per style) and is very slow.
# Importing a style file takes one request for all of them.
#
# Source: data-raw/source_styles.xml, styles made by hand and exported from
# Cytoscape 3.10.4 (File > Export > Styles to File) on 2026-11-23. To change a
# preset: edit it in the Cytoscape GUI, export it over source_styles.xml (keep
# the source names in `presets` below, or update them), rerun this script from
# the package root, then reinstall the package.
#
# Run from the package root:  source("data-raw/comparr_styles.R")
# Only needs xml2 (not a package dependency) and no Cytoscape session.

library(xml2)

source_file <- "data-raw/source_styles.xml"
output_file <- "inst/extdata/comparr_styles.xml"

# preset name = source style it's built from
presets <- c(
  fly_circuits_shapes             = "full_network_SUPER_class",
  fly_circuits_shapes_wide        = "full_network_SUPER_class_wide_nodes",
  fly_circuits_circles_female     = "full_network_all_circles_female",
  fly_circuits_circles_male       = "full_network_all_circles_female",  # recoloured below
  fly_circuits_comparative        = "oviDNx_full_network_SUPER_class_COMPARISON_NEW",
  fly_circuits_comparative_output = "oviDNx_full_circles_OUTPUT"
)
shape_presets  <- c("fly_circuits_shapes", "fly_circuits_shapes_wide")
circle_presets <- c("fly_circuits_circles_female", "fly_circuits_circles_male",
                    "fly_circuits_comparative", "fly_circuits_comparative_output")

# Comparative styles with shapes nodes: nodes from fly_circuits_shapes (as
# finished below), everything else from the named comparative preset.
comparative_shapes <- c(
  fly_circuits_comparative_shapes        = "fly_circuits_comparative",
  fly_circuits_comparative_output_shapes = "fly_circuits_comparative_output"
)

# Output-normalised copies: identical except edge width reads percent_output.
output_copies <- c(
  fly_circuits_circles_female_output = "fly_circuits_circles_female",
  fly_circuits_circles_male_output   = "fly_circuits_circles_male"
)

circle_size     <- 90
circle_font     <- 15
shape_scale     <- 90 / 75   # applied to every width and height in the shapes styles
shape_font      <- 15

male_blue <- "#0044FF"   # same blue as "more in male" in the comparative styles

# Every discrete mapping on the edge `nt` column gets exactly this list.
nt_arrow <- c(
  gaba = "T", glutamate = "T", histamine = "T",
  acetylcholine = "DELTA",
  serotonin = "OPEN_HALF_CIRCLE", octopamine = "OPEN_HALF_CIRCLE",
  dopamine = "OPEN_HALF_CIRCLE", tyramine = "OPEN_HALF_CIRCLE",
  unknown = "CIRCLE", nt_unknown = "CIRCLE", unclear = "CIRCLE", nt_unclear = "CIRCLE"
)
nt_colour <- c(
  gaba = "#000000", glutamate = "#000000", histamine = "#000000",
  acetylcholine = "#00AA00",
  serotonin = "#848484", octopamine = "#848484", dopamine = "#848484", tyramine = "#848484",
  unknown = "#848484", nt_unknown = "#848484", unclear = "#848484", nt_unclear = "#848484"
)
nt_colour_props <- c("EDGE_UNSELECTED_PAINT", "EDGE_STROKE_UNSELECTED_PAINT",
                     "EDGE_TARGET_ARROW_UNSELECTED_PAINT")

# super_class additions for the shapes styles
gold <- "#D5A245"; light_green <- "#BBF294"
extra_fill  <- c(EN = gold, AVC = gold, VC = gold, EA = gold, SN = light_green, SA = light_green)
extra_shape <- c(EN = "ELLIPSE", AVC = "ELLIPSE", VC = "ELLIPSE", EA = "ELLIPSE",
                 SN = "TRIANGLE", SA = "TRIANGLE")
# new classes take the width/height of the class they look like
size_like <- c(EN = "VC", AVC = "VC", EA = "VC", SN = "SA")

# ---- helpers -----------------------------------------------------------------

vprop <- function(style, name) {
  xml_find_first(style, sprintf(".//visualProperty[@name='%s']", name))
}

# Replace (or create) a discrete mapping's entries with `values`
set_discrete <- function(prop, column, values, type = "string") {
  old <- xml_find_first(prop, "./discreteMapping")
  if (!inherits(old, "xml_missing")) xml_remove(old)
  dm <- xml_add_child(prop, "discreteMapping", attributeName = column, attributeType = type)
  for (k in names(values)) {
    xml_add_child(dm, "discreteMappingEntry", attributeValue = k, value = values[[k]])
  }
  invisible(dm)
}

# Set or add entries in an existing discrete mapping, keeping the others
upsert_entries <- function(prop, values) {
  dm <- xml_find_first(prop, "./discreteMapping")
  for (i in seq_along(values)) {   # by position: names can be "" (blank values)
    k <- names(values)[i]
    e <- xml_find_first(dm, sprintf("./discreteMappingEntry[@attributeValue='%s']", k))
    if (inherits(e, "xml_missing")) {
      xml_add_child(dm, "discreteMappingEntry", attributeValue = k, value = values[[i]])
    } else {
      xml_set_attr(e, "value", values[[i]])
    }
  }
}

entry_values <- function(prop) {
  es <- xml_find_all(prop, "./discreteMapping/discreteMappingEntry")
  stats::setNames(xml_attr(es, "value"), xml_attr(es, "attributeValue"))
}

drop_mapping <- function(prop) {
  xml_remove(xml_find_all(prop, "./discreteMapping|./continuousMapping|./passthroughMapping"))
}

set_default <- function(style, name, value) {
  p <- vprop(style, name)
  if (inherits(p, "xml_missing")) stop("No visual property ", name)
  xml_set_attr(p, "default", value)
  invisible(p)
}

# ---- build -------------------------------------------------------------------

src <- read_xml(source_file)
out <- xml_new_root(xml_name(src), id = "comparr_styles", documentVersion = xml_attr(src, "documentVersion"))

for (preset in names(presets)) {
  from <- presets[[preset]]
  srcs <- xml_find_all(src, sprintf("./visualStyle[@name='%s']", from))
  if (length(srcs) != 1) stop("Expected one source style '", from, "', found ", length(srcs))
  style <- xml_add_child(out, srcs[[1]])        # copies the node
  xml_set_attr(style, "name", preset)

  # 1. Edge width: linear, 0 -> 1 and 100 -> 50, on the style's own column.
  ew <- vprop(style, "EDGE_WIDTH")
  cm <- xml_find_first(ew, "./continuousMapping")
  if (inherits(cm, "xml_missing")) stop(preset, ": EDGE_WIDTH has no continuous mapping")
  xml_remove(xml_children(cm))
  xml_add_child(cm, "continuousMappingPoint", attrValue = "0.0",
                equalValue = "1.0", greaterValue = "1.0", lesserValue = "1.0")
  xml_add_child(cm, "continuousMappingPoint", attrValue = "100.0",
                equalValue = "50.0", greaterValue = "50.0", lesserValue = "50.0")

  # 2. Neurotransmitter mappings: one complete list everywhere.
  set_discrete(vprop(style, "EDGE_TARGET_ARROW_SHAPE"), "nt", nt_arrow)
  for (p in nt_colour_props) {
    prop <- vprop(style, p)
    dm <- xml_find_first(prop, "./discreteMapping")
    if (!inherits(dm, "xml_missing") && xml_attr(dm, "attributeName") == "nt") {
      set_discrete(prop, "nt", nt_colour)
    }
  }

  # 3. Remove every mapping on the old `class` column (package graphs have
  #    super_class instead). Their classes all shared one value, so that value
  #    becomes the fixed default.
  for (prop in xml_find_all(style, ".//visualProperty[discreteMapping[@attributeName='class']]")) {
    drop_mapping(prop)
  }
  set_default(style, "NODE_LABEL_FONT_SIZE", "12")

  # 4. Circle styles: fixed circles. (NODE_SIZE is unused while width and
  #    height are unlocked, but is kept consistent.)
  if (preset %in% circle_presets) {
    size <- sprintf("%.1f", circle_size)
    set_default(style, "NODE_WIDTH", size)
    set_default(style, "NODE_HEIGHT", size)
    set_default(style, "NODE_SIZE", size)
    set_default(style, "NODE_SHAPE", "ELLIPSE")
    set_default(style, "NODE_LABEL_FONT_SIZE", as.character(circle_font))
  }

  # 5. Male circles: Sex Specific in male blue (fill and border).
  if (preset == "fly_circuits_circles_male") {
    upsert_entries(vprop(style, "NODE_FILL_COLOR"), c("Sex Specific" = male_blue))
    upsert_entries(vprop(style, "NODE_BORDER_PAINT"), c("Sex Specific" = male_blue))
  }

  # 6. Shapes styles: colours, shapes and sizes for the remaining super_classes.
  if (preset %in% shape_presets) {
    upsert_entries(vprop(style, "NODE_FILL_COLOR"), extra_fill)
    upsert_entries(vprop(style, "NODE_SHAPE"), extra_shape)
    for (p in c("NODE_WIDTH", "NODE_HEIGHT")) {
      prop <- vprop(style, p)
      have <- entry_values(prop)
      add <- size_like[size_like %in% names(have) & !names(size_like) %in% names(have)]
      if (length(add)) upsert_entries(prop, stats::setNames(have[add], names(add)))
    }

    # Scale every width and height (fallback and per-class), rounded to whole numbers.
    for (p in c("NODE_WIDTH", "NODE_HEIGHT")) {
      prop <- vprop(style, p)
      scaled <- function(v) sprintf("%.1f", round(as.numeric(v) * shape_scale))
      xml_set_attr(prop, "default", scaled(xml_attr(prop, "default")))
      for (e in xml_find_all(prop, "./discreteMapping/discreteMappingEntry")) {
        xml_set_attr(e, "value", scaled(xml_attr(e, "value")))
      }
    }
    set_default(style, "NODE_LABEL_FONT_SIZE", as.character(shape_font))
  }
}

# 7. Comparative styles with shapes nodes.
shapes_node <- xml_find_first(out, "./visualStyle[@name='fly_circuits_shapes']/node")
for (preset in names(comparative_shapes)) {
  base <- xml_find_first(out, sprintf("./visualStyle[@name='%s']", comparative_shapes[[preset]]))
  style <- xml_add_child(out, base)
  xml_set_attr(style, "name", preset)
  xml_replace(xml_find_first(style, "./node"), shapes_node)
}
# 8. Output-normalised circle styles.
for (preset in names(output_copies)) {
  base <- xml_find_first(out, sprintf("./visualStyle[@name='%s']", output_copies[[preset]]))
  style <- xml_add_child(out, base)
  xml_set_attr(style, "name", preset)
  cm <- xml_find_first(vprop(style, "EDGE_WIDTH"), "./continuousMapping")
  stopifnot(xml_attr(cm, "attributeName") == "percent_input")
  xml_set_attr(cm, "attributeName", "percent_output")
}
all_presets <- c(names(presets), names(comparative_shapes), names(output_copies))

# 9. Unknown, blank and missing values: white fill in every preset. The
#    fallback ("default") fill also covers NA and any unlisted value.
for (style in xml_find_all(out, "./visualStyle")) {
  fill <- vprop(style, "NODE_FILL_COLOR")
  xml_set_attr(fill, "default", "#FFFFFF")
  upsert_entries(fill, stats::setNames(rep("#FFFFFF", 3), c("unknown", "Unknown", "")))
}

# ---- checks ------------------------------------------------------------------

stopifnot(identical(xml_attr(xml_find_all(out, "./visualStyle"), "name"), all_presets))
stopifnot(length(xml_find_all(out, ".//*[@attributeName='class']")) == 0)
for (st in xml_find_all(out, "./visualStyle")) {
  arrows <- entry_values(vprop(st, "EDGE_TARGET_ARROW_SHAPE"))
  stopifnot(setequal(names(arrows), names(nt_arrow)))
}

dir.create(dirname(output_file), showWarnings = FALSE, recursive = TRUE)
write_xml(out, output_file)
message("Wrote ", output_file, ": ", paste(all_presets, collapse = ", "))
