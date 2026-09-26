
hex_alpha <- function(hex, alpha = 0.15) {
  r <- strtoi(substr(hex, 2, 3), 16)
  g <- strtoi(substr(hex, 4, 5), 16)
  b <- strtoi(substr(hex, 6, 7), 16)
  paste0("rgba(", r, ",", g, ",", b, ",", alpha, ")")
}


