#' Normalize a nerve name, collapsing left/right pairs to a single bilateral label
#'
#' Splits a `+`-joined nerve string, strips `left_`/`right_` prefixes, and
#' collapses a name into `<name>_bilateral` when both sides are present.
#'
#' @param nerve_str A single nerve name string, e.g. `"left_AbN1+right_AbN1"`.
#'   `NA` or `""` is returned unchanged.
#'
#' @return A normalized nerve name string.
#'
#' @examples
#' normalize_nerve_name("left_AbN1+right_AbN1")
#' normalize_nerve_name("left_AbN1")
#'
#' @export
normalize_nerve_name <- function(nerve_str) {
  if (is.na(nerve_str) || nerve_str == "") return(nerve_str)

  nerves <- strsplit(nerve_str, "\\+")[[1]]
  stripped <- sub("^(left|right)_", "", nerves)
  base_counts <- table(stripped)

  result_nerves <- c()
  seen <- c()

  for (i in seq_along(nerves)) {
    base <- stripped[i]
    if (base %in% seen) next
    seen <- c(seen, base)

    if (base_counts[base] >= 2) {
      result_nerves <- c(result_nerves, paste0(base, "_bilateral"))
    } else {
      result_nerves <- c(result_nerves, base)
    }
  }

  paste(result_nerves, collapse = "+")
}
