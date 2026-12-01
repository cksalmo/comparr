# Builds the package's mock dataset: two small made-up connectomes, one
# "female" and one "male", in the same shape as real input tables.
#
# Cell type names are super_class_letter, plus _F or _M for female-only and
# male-only types:
#   - super_class: DN, AN, IN, MN or SN, so add_attributes() can read it
#     from the name (no classification table needed)
#   - letter: used once across all types
# The Dimorphic types are IN_l and IN_m; all others in both datasets are
# Homologous.
#
# Every paired type has one neuron on each side; IN_r is an unpaired
# midline type with one neuron. IN_a is the hub for spoke-graph examples.
#
# Run from the package root: source("data-raw/mock_data.R")

library(dplyr)

# ---- Cell types --------------------------------------------------------------
types <- tribble(
  ~cell_type, ~in_female, ~in_male, ~nt,
  "IN_a",     TRUE,  TRUE,  "acetylcholine",   # hub
  "DN_b",     TRUE,  TRUE,  "acetylcholine",
  "DN_c",     TRUE,  TRUE,  "gaba",
  "AN_d",     TRUE,  TRUE,  "gaba",
  "AN_e",     TRUE,  TRUE,  "acetylcholine",
  "IN_f",     TRUE,  TRUE,  "gaba",
  "IN_g",     TRUE,  TRUE,  "acetylcholine",
  "IN_h_F",   TRUE,  FALSE, "acetylcholine",
  "IN_i_F",   TRUE,  FALSE, "gaba",
  "IN_j_M",   FALSE, TRUE,  "unknown",
  "IN_k_M",   FALSE, TRUE,  "acetylcholine",
  "IN_l",     TRUE,  TRUE,  "gaba",
  "IN_m",     TRUE,  TRUE,  "acetylcholine",
  "MN_n",     TRUE,  TRUE,  "unknown",
  "MN_o",     TRUE,  TRUE,  "unknown",
  "SN_p",     TRUE,  TRUE,  "acetylcholine",
  "SN_q",     TRUE,  TRUE,  "acetylcholine",
  "IN_r",     TRUE,  TRUE,  "octopamine"       # midline, unpaired
)
midline_types <- "IN_r"
dimorphic_types <- c("IN_l", "IN_m")
sex_specific_types <- c("IN_h_F", "IN_i_F", "IN_j_M", "IN_k_M")

# ---- Connections -------------------------------------------------------------
# Synapses per neuron pair: *_ipsi from each neuron to the same-side neuron
# of the target type, *_contra to the opposite-side one. For edges to or
# from the midline type only *_ipsi is used (each side's neuron <-> the one
# midline neuron). NA = the connection can't exist (a type is missing).
connections <- tribble(
  ~from,    ~to,      ~f_ipsi, ~f_contra, ~m_ipsi, ~m_contra,
  # Inputs to the hub
  "SN_p",   "IN_a",   12, 0,    12, 0,
  "SN_q",   "IN_a",    8, 2,     6, 4,
  "DN_c",   "IN_a",    5, 5,     4, 6,
  "IN_i_F", "IN_a",    6, 4,    NA, NA,      # female only
  "IN_k_M", "IN_a",   NA, NA,    7, 4,       # male only
  "IN_l",   "IN_a",   14, 2,     4, 1,       # much stronger in females
  "IN_r",   "IN_a",    6, 0,     6, 0,       # midline
  # Reciprocal with the hub: shared
  "DN_b",   "IN_a",   10, 3,     9, 3,
  "IN_a",   "DN_b",    6, 0,     7, 0,
  "IN_f",   "IN_a",    9, 4,     8, 5,
  "IN_a",   "IN_f",    5, 2,     6, 2,
  # Reciprocal with the hub: female only
  "AN_d",   "IN_a",    7, 1,     6, 2,
  "IN_a",   "AN_d",    8, 0,     0, 0,       # one-way in males
  "IN_h_F", "IN_a",   11, 0,    NA, NA,
  "IN_a",   "IN_h_F",  7, 3,    NA, NA,
  # Reciprocal with the hub: male only
  "AN_e",   "IN_a",    6, 2,     7, 1,
  "IN_a",   "AN_e",    0, 0,     9, 0,       # one-way in females
  "IN_j_M", "IN_a",   NA, NA,   12, 0,
  "IN_a",   "IN_j_M", NA, NA,    6, 3,
  # Outputs of the hub
  "IN_a",   "IN_g",    4, 6,    10, 6,
  "IN_a",   "IN_m",    3, 0,    11, 4,       # much stronger in males
  "IN_a",   "MN_n",   15, 0,    13, 0,
  "IN_a",   "MN_o",    9, 0,     0, 0,       # female only
  "IN_a",   "DN_c",    0, 0,     5, 0,       # male only
  # The rest of the circuit
  "SN_p",   "IN_f",   10, 0,    10, 0,
  "SN_q",   "IN_g",    8, 0,     8, 0,
  "SN_p",   "IN_l",    6, 0,     2, 0,
  "DN_b",   "MN_n",    6, 0,     6, 0,
  "DN_c",   "MN_o",    5, 2,     5, 2,
  "DN_b",   "AN_e",    0, 4,     0, 4,
  "AN_d",   "DN_c",    3, 0,     3, 0,
  "AN_e",   "DN_b",    3, 0,     4, 0,
  "IN_f",   "MN_n",    8, 0,     8, 0,
  "IN_g",   "MN_o",    7, 0,     9, 0,
  "IN_h_F", "MN_o",    6, 0,    NA, NA,
  "IN_i_F", "IN_h_F",  5, 0,    NA, NA,
  "IN_j_M", "MN_n",   NA, NA,    6, 0,
  "IN_k_M", "IN_j_M", NA, NA,    5, 0,
  "IN_l",   "MN_n",    7, 0,     3, 0,
  "IN_m",   "MN_o",    4, 0,     8, 0,
  "IN_r",   "MN_n",    4, 0,     4, 0,
  "IN_r",   "MN_o",   3, 0,    3, 0
)

# ---- Neurons -----------------------------------------------------------------
make_neurons <- function(present, prefix) {
  types %>%
    filter(.data[[present]]) %>%
    select(cell_type) %>%
    cross_join(tibble(side = c("left", "right"))) %>%
    mutate(side = ifelse(cell_type %in% midline_types, "midline", side)) %>%
    distinct() %>%
    mutate(root_id = sprintf("%s%03d", prefix, row_number())) %>%
    select(root_id, cell_type, side) %>%
    as.data.frame()
}
mock_neurons_f <- make_neurons("in_female", "f")
mock_neurons_m <- make_neurons("in_male", "m")

# ---- Neuron-level edges ------------------------------------------------------
make_edges <- function(neurons, ipsi_col, contra_col) {
  conn <- connections %>%
    select(from, to, ipsi = all_of(ipsi_col), contra = all_of(contra_col)) %>%
    filter(!is.na(ipsi))
  conn %>%
    inner_join(neurons, by = c("from" = "cell_type"), relationship = "many-to-many") %>%
    rename(pre = root_id, side_pre = side) %>%
    inner_join(neurons, by = c("to" = "cell_type"), relationship = "many-to-many") %>%
    rename(post = root_id, side_post = side) %>%
    mutate(count = case_when(
      side_pre == "midline" | side_post == "midline" ~ ipsi,
      side_pre == side_post                          ~ ipsi,
      TRUE                                           ~ contra
    )) %>%
    filter(count > 0) %>%
    select(pre, post, count) %>%
    as.data.frame()
}
mock_edges_f <- make_edges(mock_neurons_f, "f_ipsi", "f_contra")
mock_edges_m <- make_edges(mock_neurons_m, "m_ipsi", "m_contra")

# ---- Cell-type edges, built from the neuron-level edges ----------------------
make_type_edges <- function(edges, neurons) {
  edges %>%
    left_join(neurons, by = c("pre" = "root_id")) %>%
    rename(from = cell_type) %>%
    left_join(neurons, by = c("post" = "root_id")) %>%
    rename(to = cell_type) %>%
    group_by(from, to) %>%
    summarise(synapses = sum(count), .groups = "drop") %>%
    as.data.frame()
}
mock_type_edges_f <- make_type_edges(mock_edges_f, mock_neurons_f)
mock_type_edges_m <- make_type_edges(mock_edges_m, mock_neurons_m)

# ---- Lookup tables -----------------------------------------------------------
# Only non-Homologous types are listed: types missing from a dimorphism table
# count as Homologous.
mock_dimorphism_LUT <- types %>%
  filter(cell_type %in% c(dimorphic_types, sex_specific_types)) %>%
  mutate(dimorphism = ifelse(cell_type %in% dimorphic_types, "Dimorphic", "Sex Specific")) %>%
  select(cell_type, dimorphism) %>%
  as.data.frame()

mock_nt_LUT <- types %>%
  select(cell_type, consensus_neurotransmitter = nt) %>%
  as.data.frame()

mock_midline <- data.frame(cell_type = midline_types)

# ---- Checks ------------------------------------------------------------------
stopifnot(
  !anyDuplicated(mock_neurons_f$root_id), !anyDuplicated(mock_neurons_m$root_id),
  sum(mock_edges_f$count) == sum(mock_type_edges_f$synapses),
  sum(mock_edges_m$count) == sum(mock_type_edges_m$synapses),
  !any(c("IN_j_M", "IN_k_M") %in% mock_neurons_f$cell_type),
  !any(c("IN_h_F", "IN_i_F") %in% mock_neurons_m$cell_type)
)

usethis::use_data(mock_neurons_f, mock_neurons_m,
                  mock_edges_f, mock_edges_m,
                  mock_type_edges_f, mock_type_edges_m,
                  mock_dimorphism_LUT, mock_nt_LUT, mock_midline,
                  overwrite = TRUE)
