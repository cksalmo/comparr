#' Load the comparr style presets into Cytoscape
#'
#' Imports all of the package's Cytoscape style presets (listed by
#' [comparr_style_names()]) in one go, without applying them to any
#' network. Afterwards they appear in Cytoscape's style list, and can be
#' applied in the GUI or with `RCy3::setVisualStyle()`.
#'
#' This is much faster than building styles through RCy3, which takes one
#' request to Cytoscape per style setting. It's still slow in a session with
#' many networks open (with ~200 networks, Cytoscape took over 10 minutes), so
#' run it at the start of a session, before loading networks. Styles are
#' saved with the session, so this only needs doing once per session file.
#'
#' Presets already in Cytoscape are only ever replaced with
#' `overwrite = TRUE`, so edits made to them in the GUI are never lost by
#' accident:
#'
#' - If all the presets are already loaded, nothing happens.
#' - If only some are loaded, it stops with an error. Cytoscape imports a
#'   style file all or nothing, and importing over existing styles would add
#'   renamed duplicates, so loading the missing ones means replacing the rest.
#' - With `overwrite = TRUE`, the loaded presets are deleted and the whole set
#'   is imported again, discarding any GUI edits to them.
#'
#' To keep GUI edits to a preset, save it under a new name before using
#' `overwrite = TRUE`: in Cytoscape's Style panel, use the menu next to the
#' style name and choose "Copy Style...", or run
#' `RCy3::copyVisualStyle("fly_circuits_shapes", "my_fly_circuits_shapes")`.
#'
#' Requires the RCy3 package and a running Cytoscape session.
#'
#' @param overwrite Replace any presets already loaded in Cytoscape,
#'   discarding GUI edits to them. Default `FALSE`: never replace anything.
#' @inheritParams comparr_style_names
#'
#' @return The names of the styles in `file`, invisibly.
#'
#' @examples
#' \dontrun{
#' load_comparr_styles()
#' RCy3::setVisualStyle("fly_circuits_comparative")
#' }
#'
#' @export
load_comparr_styles <- function(overwrite = FALSE,
                                file = system.file("extdata", "comparr_styles.xml",
                                                   package = "comparr")) {

  wanted <- comparr_style_names(file)   # also checks the file exists
  file <- normalizePath(path.expand(file)) # Cytoscape doesn't expand "~"

  if (!requireNamespace("RCy3", quietly = TRUE)) {
    stop("Package 'RCy3' is required. Install with: install.packages('BiocManager'); BiocManager::install('RCy3')")
  }

  present <- intersect(wanted, RCy3::getVisualStyleNames())

  keep_edits_tip <- paste0(
    "If you have made edits to any presets and want to preserve them, be sure to ",
    "save them under a new name before using overwrite = TRUE (Cytoscape Style panel: ",
    "Copy Style..., or RCy3::copyVisualStyle(\"", present[1], "\", \"my_", present[1], "\"))."
  )

  if (length(present) == length(wanted) && !overwrite) {
    message("All ", length(wanted), " styles already loaded: ", paste(wanted, collapse = ", "),
            ". Nothing imported. To replace them with the package versions, use overwrite = TRUE. ",
            keep_edits_tip)
    return(invisible(wanted))
  }

  if (length(present) > 0 && !overwrite) {
    stop("Some presets are already loaded in Cytoscape: ", paste(present, collapse = ", "),
         ". Missing: ", paste(setdiff(wanted, present), collapse = ", "), ". ",
         "Cytoscape imports the style file all or nothing, so loading the missing ones ",
         "means replacing the loaded ones, which would discard any GUI edits to them. ",
         "To go ahead, run load_comparr_styles(overwrite = TRUE). ", keep_edits_tip,
         call. = FALSE)
  }

  if (length(present) > 0) {
    message("Replacing ", length(present), " style(s) already in Cytoscape: ",
            paste(present, collapse = ", "))
    for (s in present) RCy3::deleteVisualStyle(s)
  }

  message("Importing ", length(wanted), " styles into Cytoscape...")
  tryCatch(
    RCy3::importVisualStyles(file),
    error = function(e) {
      stop("Cytoscape didn't finish importing the styles in time (", conditionMessage(e), "). ",
           "With many networks open it can take minutes and may still be running: wait, ",
           "then run load_comparr_styles() again to check.", call. = FALSE)
    }
  )

  missing <- setdiff(wanted, RCy3::getVisualStyleNames())
  if (length(missing) > 0) {
    warning("Not loaded: ", paste(missing, collapse = ", "),
            ". Cytoscape may still be importing; run load_comparr_styles() again to check.",
            call. = FALSE)
  } else {
    message("Loaded: ", paste(wanted, collapse = ", "))
  }

  invisible(wanted)
}
