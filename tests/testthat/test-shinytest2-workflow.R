
stop_app <- function(app) {
  try(app$stop(), silent = TRUE)
  px <- attr(app, "bg_process")
  if (!is.null(px)) try(px$kill(), silent = TRUE)
}
