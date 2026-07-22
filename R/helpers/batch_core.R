
#' Edge-level NCT results (Holm-adjusted p by default).
nct_edge_table <- function(res, labels = NULL) {
  ep <- res$einv.pvals
  if (is.null(ep) || !is.data.frame(ep) || nrow(ep) == 0) return(NULL)
  relabel <- function(x) { x <- as.character(x); if (is.null(labels)) x else ifelse(x %in% names(labels), unname(labels[x]), x) }
  nms <- names(ep)
  pcol <- grep("^p", nms, ignore.case = TRUE, value = TRUE); pcol <- if (length(pcol)) pcol[1] else nms[3]
  scol <- grep("statistic", nms, ignore.case = TRUE, value = TRUE); scol <- if (length(scol)) scol[1] else nms[length(nms)]
  out <- data.frame(Edge = paste0(relabel(ep[[nms[1]]]), " — ", relabel(ep[[nms[2]]])),
                    Difference = round(as.numeric(ep[[scol]]), 4), p_adjusted = round(as.numeric(ep[[pcol]]), 4),
                    stringsAsFactors = FALSE)
  out$Significant <- ifelse(is.na(out$p_adjusted), "—", ifelse(out$p_adjusted < 0.05, "Yes", "No"))
  out[order(out$p_adjusted, na.last = TRUE), ]
}
