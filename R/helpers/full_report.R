  spec_keys <- vapply(specs, function(s) s$key, "")
  fig <- function(key) {
    i <- match(key, spec_keys)
    if (is.na(i)) return("")
    s <- specs[[i]]
    tryCatch(html_figure(sprintf("Figure %d", i), s$caption, png_data_uri(s$draw, width = s$width %||% 7, height = s$height %||% 6)),
             error = function(e) "")
  }
