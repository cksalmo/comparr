#' Names of the Cytoscape style presets shipped with comparr
#'
#' Lists the styles in a Cytoscape style file, by default the package's own
#' presets (loaded with [load_comparr_styles()]):
#'
#' - `fly_circuits_shapes`, `fly_circuits_shapes_wide`: circuit graphs, node
#'   colour and shape by `super_class`, border by `dimorphism`, edge width by
#'   `percent_input`.
#' - `fly_circuits_circles_female`, `fly_circuits_circles_male`: circuit
#'   graphs as 90 x 90 circles coloured by `dimorphism` (Sex Specific orange
#'   for female, blue for male), edge width by `percent_input`.
#' - `fly_circuits_circles_female_output`, `fly_circuits_circles_male_output`:
#'   the same, with edge width by `percent_output`.
#' - `fly_circuits_comparative`, `fly_circuits_comparative_output`: male minus
#'   female graphs from [subtract_graphs()], as 90 x 90 circles coloured by
#'   `dimorphism`. Edge colour runs from orange (more in female) through white
#'   to blue (more in male), using `difference_input` or `difference_output`;
#'   edge width and transparency use the matching `abs_difference_*` column.
#' - `fly_circuits_comparative_shapes`, `fly_circuits_comparative_output_shapes`:
#'   the same edges, with the nodes of `fly_circuits_shapes`.
#'
#' All of them style edges by the `nt` edge column (arrow shape and colour)
#' and map edge width linearly from 0-100 to 1-50. None maps node position;
#' use [apply_coordinate_mapping()] for graphs with `x_coord`/`y_coord`.
#'
#' Doesn't need Cytoscape.
#'
#' @param file A Cytoscape style file (`.xml`). Default: the package's presets.
#'
#' @return A character vector of style names, in file order.
#'
#' @examples
#' comparr_style_names()
#'
#' @export
comparr_style_names <- function(file = system.file("extdata", "comparr_styles.xml",
                                                   package = "comparr")) {

  file <- path.expand(file)
  if (!nzchar(file) || !file.exists(file)) {
    stop("Style file not found: '", file, "'")
  }

  lines <- readLines(file, warn = FALSE)
  hits <- regmatches(lines, regexpr('<visualStyle name="[^"]*"', lines))
  if (length(hits) == 0) {
    stop("No styles found in '", file, "'. Is it a Cytoscape style (.xml) export?")
  }
  sub('^<visualStyle name="([^"]*)"$', "\\1", hits)
}
