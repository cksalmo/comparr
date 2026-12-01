# comparr

Tools for comparing connectivity between two connectomes, and for turning
those comparisons into publication-ready network figures in
[Cytoscape](https://cytoscape.org).

> **Status:** comparr is currently set up for comparisons across
> sexes in insects. It requires one female and one male dataset. Several argument names, labels
> and categories assume this (e.g. `female_type_edges`, the `F`/`M` hub
> suffixes, the dimorphism categories `Homologous` / `Dimorphic` /
> `Sex Specific`). Settings for more general comparisons between any two
> connectomes are under development.

With two connectomes reduced to cell-type graphs, comparr can:

- **compare one cell type across the two datasets** in "spoke" graphs of
  its inputs, outputs and reciprocal partners, showing which partners are
  shared and which are found in only one dataset;
- **build circuit graphs** for a set of cell types in each dataset, and a
  **difference graph** (male − female) of every connection;
- **split cell types into left and right** (lateralised graphs), with
  symmetric layouts;
- **send everything to Cytoscape** with ready-made styles, and **tune the
  layout by hand** there.

![Comparative connectivity of DNp13 in the female and male nerve cord](man/figures/matsliah_salmon_2026_fig8.png)

*An example of the type of analysis enabled by comparr. Adapted from Figure 8 of [Matsliah, Salmon et al. (2026)](https://www.biorxiv.org/content/10.64898/2026.06.14.732053v2). A comparative study of the descending neuron DNp13 in male and female* Drosophila melanogaster. *Panels D and E are spoke and circuit graphs made with comparr.*

## Installation

```r
# install.packages("remotes")
remotes::install_github("cksalmo/comparr")
```

The Cytoscape functions also need:

- [Cytoscape](https://cytoscape.org/download.html) (desktop app), running
  while you use them;
- the RCy3 package, from Bioconductor:

  ```r
  install.packages("BiocManager")
  BiocManager::install("RCy3")
  ```

Everything else works without them.

## Preparing your own data

For each dataset being compared, you need:

1. **A neuron table**: one row per neuron, with its ID, cell type and side
   (`"left"` / `"right"`; side is only needed for lateralised graphs).
   Read IDs as text: long numeric IDs lose digits as numbers.
2. **A neuron-to-neuron edge table**: `pre`, `post`, `count`. Apply your
   own synapse threshold and remove self-connections first.
3. **A cell-type edge table**: `from`, `to`, `synapses`, built from the
   neuron edges:

   ```r
   library(dplyr)
   type_edges <- neuron_edges %>%
     left_join(neurons, by = c("pre" = "root_id")) %>% rename(from = cell_type) %>%
     left_join(neurons, by = c("post" = "root_id")) %>% rename(to = cell_type) %>%
     group_by(from, to) %>%
     summarise(synapses = sum(count), .groups = "drop")
   ```

And, shared by both datasets:

4. **A dimorphism table**: `cell_type`, `dimorphism`. Only Dimorphic and
   Sex Specific types need to be listed: **cell types missing from the
   table are treated as Homologous.** A cell type must have one value only.
   To change calls, use `update_dimorphism_LUT()` once, where you build the
   table, so every analysis uses the same calls.
5. **A neurotransmitter table** (optional): `cell_type`,
   `consensus_neurotransmitter`.
6. **A midline table** (lateralised graphs only): `cell_type`, listing
   unpaired cell types that shouldn't be split into left and right.

**super_class** (DN, AN, IN, MN, …) drives layouts, node sizes and
shapes. It's taken from an existing `super_class` value if your graph has
one, otherwise from the start of the cell type name (`DN`, `AN`, `IN`,
`MN`, `SN`, `SA`). **If your cell type names don't start with their
super_class** (e.g. a motor neuron called `iii1`), pass a
`classification_table` to `add_attributes()` (e.g.
`list(MN = c("iii1", "tpn"))`) or add a `super_class` column; otherwise
those types are classed `"Other"`.


## The mock dataset

comparr ships with two small mock connectomes, one female and one
male, in the same shape as real input tables. All the examples below use
them.

| Object | What it is |
|---|---|
| `mock_neurons_f`, `mock_neurons_m` | One row per neuron: `root_id`, `cell_type`, `side` |
| `mock_edges_f`, `mock_edges_m` | Neuron-to-neuron synapse counts: `pre`, `post`, `count` |
| `mock_type_edges_f`, `mock_type_edges_m` | The same, summed by cell type: `from`, `to`, `synapses` |
| `mock_dimorphism_LUT` | Dimorphism call per cell type: `cell_type`, `dimorphism` |
| `mock_nt_LUT` | Neurotransmitter per cell type: `cell_type`, `consensus_neurotransmitter` |
| `mock_midline` | Unpaired cell types that sit on the midline: `cell_type` |

The 18 cell types are named by super_class and a letter (`DN_b`, `IN_a`,
`MN_n`, …), plus `_F` or `_M` for the four that exist in only one sex.
`IN_l` and `IN_m` are Dimorphic; the rest are Homologous. `IN_a` is the
hub used for the spoke graphs.

## Spoke graphs: one cell type, female vs male

```r
library(comparr)

spokes <- run_three_panel_comparison(
  coi                = "IN_a",
  female_type_edges  = mock_type_edges_f,
  male_type_edges    = mock_type_edges_m,
  dimorphism_LUT     = mock_dimorphism_LUT,
  plot_threshold_pct = 1,          # keep partners at >= 1% of input or output
  nt_consensus       = mock_nt_LUT,
  save_pdf           = FALSE
)
```

This builds three graphs: what `IN_a` sends to (outward), what it receives
from (inward), and partners it connects to in both directions
(reciprocal). The cell type appears twice, as `IN_aF` and `IN_aM`; each
partner is placed by whether it connects to one or both, and coloured by
its dimorphism. A rough preview is drawn in R; the figures come from
Cytoscape:

```r
export_directional_graphs_to_cytoscape(
  results        = spokes,
  coi            = "IN_a",
  arrow_mode     = "by_nt",         # arrow and edge colour by neurotransmitter
  nt_consensus   = mock_nt_LUT,
  dimorphism_LUT = mock_dimorphism_LUT,
  style_preset   = "small_circles"
)
```

![Spoke graphs for IN_a in the mock dataset](man/figures/mock_data_examples_comparative_spoke.png)

A Sex Specific cell type can't be compared this way, and gives an error.

## Circuit graphs: female, male, and male − female

```r
library(igraph)

circuit_types <- c("SN_p", "DN_b", "AN_d", "IN_a", "IN_l", "IN_h_F", "IN_j_M", "MN_n")

# Percent of input/output against the whole dataset, then keep the
# circuit's edges above 1%
circuit_edges <- function(full) {
  e <- add_percent_columns(full, full_edges = full)
  e <- e[e$from %in% circuit_types & e$to %in% circuit_types, ]
  e[e$percent_input >= 1 | e$percent_output >= 1, ]
}

build_graph <- function(edges, dim_lut, nt_lut) {
  g <- graph_from_data_frame(edges)
  g <- add_attributes(g, dim_lut)      # super_class and dimorphism
  add_nt_attribute(g, nt_lut)          # neurotransmitter
}

g_f  <- build_graph(circuit_edges(mock_type_edges_f), mock_dimorphism_LUT, mock_nt_LUT)
g_m  <- build_graph(circuit_edges(mock_type_edges_m), mock_dimorphism_LUT, mock_nt_LUT)
g_mf <- subtract_graphs(g_m, g_f, labels = c("m", "f"))
```

`subtract_graphs()` keeps every edge from either sex, with the difference
in percent input and percent output (positive = stronger in males).

Percentages are computed against the **whole** dataset before the circuit
is cut out, so they mean "% of this neuron's total input", not "% of its
input from within the circuit".

Give all three graphs the same starting layout, built from the difference
graph (it has every node), so they line up. Node positions are stored as
`x_coord`/`y_coord` attributes, which Cytoscape reads:

```r
layer_order <- c("DN", "AN", "IN", "MN", "SN")        # one row each, top to bottom
layer <- match(V(g_mf)$super_class, layer_order)
layer[is.na(layer)] <- length(layer_order) + 1        # any other super_class at the bottom
layer <- match(layer, sort(unique(layer)))            # skip empty rows
xy <- layout_with_sugiyama(g_mf, layers = layer)$layout
lay <- data.frame(name = V(g_mf)$name,
                  x = (xy[, 1] - mean(range(xy[, 1]))) * 100,
                  y = (max(xy[, 2]) - xy[, 2]) * 250)  # Cytoscape's y points down

g_f  <- apply_layout_table(g_f,  lay)
g_m  <- apply_layout_table(g_m,  lay)
g_mf <- apply_layout_table(g_mf, lay)
```

![Female, male and male - female circuit graphs from the mock dataset](man/figures/mock_data_examples_comparative_standard.png)

## Lateralised graphs: left and right

Each cell type becomes two nodes, `X_L` and `X_R`, showing which
connections stay on one side and which cross the midline. Side belongs to
neurons, so these are built from the neuron-level edges:

```r
lat_f <- lateralize_type_edges(mock_edges_f, mock_neurons_f, midline = mock_midline)
lat_m <- lateralize_type_edges(mock_edges_m, mock_neurons_m, midline = mock_midline)

# Lookup tables are keyed by cell type: expand them to X_L / X_R as well
dim_lut_lat <- lateralize_lut(mock_dimorphism_LUT, midline = mock_midline)
nt_lut_lat  <- lateralize_lut(mock_nt_LUT, midline = mock_midline)

base_type <- function(x) sub("_(L|R)$", "", x)
circuit_edges_lat <- function(full) {
  e <- add_percent_columns(full, full_edges = full)
  e <- e[base_type(e$from) %in% circuit_types & base_type(e$to) %in% circuit_types, ]
  e[e$percent_input >= 1 | e$percent_output >= 1, ]
}

g_f_lat  <- build_graph(circuit_edges_lat(lat_f), dim_lut_lat, nt_lut_lat)
g_m_lat  <- build_graph(circuit_edges_lat(lat_m), dim_lut_lat, nt_lut_lat)
g_mf_lat <- subtract_graphs(g_m_lat, g_f_lat, labels = c("m", "f"))

# Left side on the left, right side mirrored on the right, midline types
# on the axis
lay_lat  <- layout_symmetric(g_mf_lat)
g_f_lat  <- apply_layout_table(g_f_lat,  lay_lat)
g_m_lat  <- apply_layout_table(g_m_lat,  lay_lat)
g_mf_lat <- apply_layout_table(g_mf_lat, lay_lat)
```

![Lateralised female, male and male - female graphs from the mock dataset](man/figures/mock_data_examples_comparative_lateralized.png)

## Sending circuit graphs to Cytoscape

comparr ships Cytoscape style presets (`comparr_style_names()`).
Load them once per Cytoscape session, then apply one per network:

| Graph | Edge width by % input | Edge width by % output |
|---|---|---|
| Female | `fly_circuits_circles_female` | `fly_circuits_circles_female_output` |
| Male | `fly_circuits_circles_male` | `fly_circuits_circles_male_output` |
| Male − female | `fly_circuits_comparative` | `fly_circuits_comparative_output` |

```r
library(RCy3)
load_comparr_styles()

createNetworkFromIgraph(g_mf_lat, title = "lat_M-F", collection = "mock")
createNetworkFromIgraph(g_f_lat,  title = "lat_F",   collection = "mock")
createNetworkFromIgraph(g_m_lat,  title = "lat_M",   collection = "mock")

# The presets don't position nodes: map position from x_coord / y_coord
for (s in c("fly_circuits_comparative", "fly_circuits_circles_female", "fly_circuits_circles_male")) {
  updateStyleMapping(s, mapVisualProperty("NODE_X_LOCATION", "x_coord", "p", network = "lat_M-F"))
  updateStyleMapping(s, mapVisualProperty("NODE_Y_LOCATION", "y_coord", "p", network = "lat_M-F"))
}
setVisualStyle("fly_circuits_comparative",    network = "lat_M-F")
setVisualStyle("fly_circuits_circles_female", network = "lat_F")
setVisualStyle("fly_circuits_circles_male",   network = "lat_M")
```

Loading the presets is slow when many networks are open, so do it at the
start of a session.

## Tuning the layout by hand

The figure gets its final look in Cytoscape: drag nodes, bend edges,
recolour or resize nodes. Do it on **one** network, then mirror and copy
it so every version matches.

**Lateralised graphs:** drag only the `_L` nodes into place (bends and
colour/size edits can go on either side), then:

```r
setCurrentNetwork("lat_M-F")             # these read the selected network
mirror_cytoscape_layout("lat_M-F")       # each _R node to the mirror image of its _L twin
mirror_cytoscape_edge_bends("lat_M-F")   # each bent edge's twin gets the mirror-image bend
mirror_cytoscape_node_styles("lat_M-F")  # colour/size edits copied to each twin

copy_cytoscape_layout(from = "lat_M-F", to = c("lat_F", "lat_M"))
```

**Plain graphs:** tune one network, then `copy_cytoscape_layout()` it to
the others.

Repeat as often as you like. Two things to know:

- **Run the matching code right after editing.** Dragged positions exist
  only on screen until it saves them; anything that re-applies a style
  before then moves nodes back.
- **Hand edits live in Cytoscape.** Re-creating the networks loses them.
  Save the Cytoscape session, or save positions with
  `get_cytoscape_layout()` and reapply them next time with
  `apply_layout_table()`.

If some edges are bent in a target network but straight in the one you
copy from, `copy_cytoscape_layout()` stops and asks you to choose:
`remove_bends = TRUE` (make the targets match exactly) or
`remove_bends = FALSE` (keep those bends).

## Other functions

| Function | What it does |
|---|---|
| `amalgamate_nodes()` | Merge several cell types into one node |
| `get_connected_nodes()` | Find partners of a set of cell types above a weight threshold |
| `expand_network_multilevel_upstream()` / `_downstream()` | Grow a circuit from seed cell types, hop by hop |
| `all_inputs_above_threshold_group()` / `all_outputs_above_threshold_group()` | Strong inputs to / outputs from a group of cell types |
| `build_sex_comparison()`, `plot_sex_difference_matrices()` | Female and male connectivity matrices, and their differences |
| `run_three_panel_comparison_batch()` | Spoke graphs for many cell types at once |

See each function's help page (`?amalgamate_nodes`) for details.

## License

MIT
