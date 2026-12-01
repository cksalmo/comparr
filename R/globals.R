# These are dplyr/NSE column-name symbols referenced as bare names inside
# dplyr verbs (filter/mutate/arrange/etc.) throughout the package, and the
# package's own lazy-loaded default-data objects. Declaring them here avoids
# spurious "no visible binding for global variable" NOTEs from R CMD check -
# they are not actual global variables, this is standard practice for
# tidyverse-style NSE code in a package (see https://r-pkgs.org/data.html).
utils::globalVariables(c(
  "cell_type", "dimorphism", "super_class", "nt", "synapses",
  "from", "to", "weight", "weight_capped", "percent",
  "queried_node", "partner_node", "node",
  "total_partner_input", "total_partner_output",
  "percent_of_input", "percent_of_output", "percent_of_total",
  "From", "To", "Level", "Primary", "Secondary", "Tertiary", "total",
  "from_dimorphism", "percent_male", "percent_female", "difference",
  "edge_status", "group", "name", "percent_input", "max_pct"
))
