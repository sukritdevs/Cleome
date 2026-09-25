#' @include utils.R
NULL

# layout_columns() compatibility wrapper.
#
# bslib::layout_columns() treats every unnamed child as its own grid cell, and
# a tagList() child is flattened into several cells. Modules here pass
# tagList(card, card, ...) to mean "one column containing these cards", which
# produced tall blank gaps between cards. This wrapper wraps each unnamed
# tagList in a single stacked <div> so it becomes exactly one column.
layout_columns <- function(...) {
  dots <- list(...)
  nm <- names(dots) %||% rep("", length(dots))
  stack <- nm == "" & vapply(dots, inherits, logical(1), "shiny.tag.list")
  dots[stack] <- lapply(dots[stack], function(x) div(class = "cl-col-stack", x))
  do.call(bslib::layout_columns, dots)
}

# card_body() defaults to fillable = TRUE, which makes children (DataTables, plots)
# share the card's height like a dashboard tile. Here cards hold ordinary content
# (a table followed by a download button, a form followed by a result), and the
# fillable default made buttons overlap tables. Default to non-fillable.
card_body <- function(..., fillable = FALSE) bslib::card_body(..., fillable = fillable)
