#' Lower bound of age groups given as numbers or labels
#'
#' Census and survey tabulations label age groups as `15-19`, `15 - 20`
#' (Mortpak), `15 to 19`, `<5` or `85+`. This returns the lower bound of each
#' (`15`, `15`, `15`, `0`, `85`), keeps numbers as they are, and gives `NA`
#' for anything else, such as a `Total` row.
#'
#' @param x Vector of ages or age group labels.
#' @return Numeric vector.
#' @noRd
age_label_start <- function(x) {
  if (is.numeric(x)) {
    return(as.numeric(x))
  }
  v <- trimws(as.character(x))
  out <- suppressWarnings(as.numeric(v))
  under <- is.na(out) & grepl("^(<|under\\s)", v, ignore.case = TRUE)
  out[under] <- 0
  label <- is.na(out) & grepl("^\\d+(\\.\\d+)?\\s*(-|–|—|to\\b|\\+)", v, ignore.case = TRUE)
  out[label] <- as.numeric(sub("^(\\d+(\\.\\d+)?).*$", "\\1", v[label]))
  out
}

#' Is an age group label a total over all ages?
#'
#' @param x Vector of ages or age group labels.
#' @return Logical vector, `TRUE` for labels such as `Total` or `All ages`.
#' @noRd
is_total_age_label <- function(x) {
  v <- tolower(trimws(as.character(x)))
  !is.na(v) & v %in% c("total", "all", "all ages", "allages", "todos", "toutes", "ensemble")
}
