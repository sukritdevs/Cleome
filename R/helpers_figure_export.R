#' @include utils.R
NULL

FIG_DEFAULT_DPI <- 600L

#' Resolution (dpi) the user chose in the top bar; always a sane integer.
export_dpi <- function(rv = NULL) {
  d <- suppressWarnings(as.integer(tryCatch(rv$export_dpi, error = function(e) NULL) %||% FIG_DEFAULT_DPI))
  if (length(d) != 1 || is.na(d) || d < 72L) FIG_DEFAULT_DPI else min(d, 2400L)
}
