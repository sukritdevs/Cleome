
#' Push the manifest's labels onto every stored display-name vector.
#'
#' rv$node_names (and rv$dag_node_names) are copied from the manifest when a
#' network/DAG is estimated, so labels edited afterwards used to be invisible
#' to every figure until the analysis was re-run. Labels are display-only —
#' the estimation itself uses the raw column names — so they can be refreshed
#' in place.
refresh_display_labels <- function(rv) {
  vm <- isolate(rv$var_manifest)
  if (is.null(vm)) return(invisible(FALSE))
  lab <- function(v) {
    l <- vm[[v]]$label
    if (is.null(l) || is.na(l) || !nzchar(trimws(as.character(l)))) v else as.character(l)
  }
  changed <- FALSE
  for (fld in c("node_names", "dag_node_names")) {
    cur <- isolate(rv[[fld]])
    if (is.null(cur) || is.null(names(cur)) || !all(names(cur) %in% names(vm))) next
    new <- stats::setNames(vapply(names(cur), lab, character(1)), names(cur))
    if (!identical(unname(as.character(cur)), unname(new))) {
      if (identical(fld, "node_names")) {
        cdf <- isolate(rv$centrality_df)
        if (!is.null(cdf) && "Node" %in% colnames(cdf) && nrow(cdf) == length(cur) &&
            identical(as.character(cdf$Node), unname(as.character(cur)))) {
          cdf$Node <- unname(new)
          rv$centrality_df <- cdf
        }
      }
      rv[[fld]] <- new
      changed <- TRUE
    }
  }
  invisible(changed)
}

hex_alpha <- function(hex, alpha = 0.15) {
  r <- strtoi(substr(hex, 2, 3), 16)
  g <- strtoi(substr(hex, 4, 5), 16)
  b <- strtoi(substr(hex, 6, 7), 16)
  paste0("rgba(", r, ",", g, ",", b, ",", alpha, ")")
}


