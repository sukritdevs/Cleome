
# Full analysis report (HTML; the PDF export renders this same HTML).
#
# Publication-oriented: numbered APA-style tables, embedded figures, the
# structured Methods draft, interpretation notes with hyperlinked citations, the
# decision trail, software versions and a reference list. Sections appear only
# when requested AND available. The function returns a character vector of HTML
# lines (first "<!DOCTYPE html><html><head>", last "</body></html>").

REPORT_SECTION_CHOICES <- c(
  "Methods (structured draft)"       = "methods",
  "Network summary and figure"       = "summary",
  "Strongest edges"                  = "edges",
  "Centrality"                       = "centrality",
  "Accuracy and stability"           = "stability",
  "Communities"                      = "communities",
  "Bridge centrality"                = "bridge",
  "Predictability"                   = "predictability",
  "Directed acyclic graph (DAG)"     = "dag",
  "Analysis decisions (decision log)" = "decisions"
)

# data frame -> APA table string (numbers formatted, text escaped)
.fr_table <- function(df, number, title, note = NULL, digits = 3) {
  if (is.null(df) || nrow(df) == 0) return("")
  fmt <- function(x) if (is.numeric(x)) ifelse(is.na(x), "—", formatC(x, format = "f", digits = digits)) else html_esc(as.character(x))
  rows <- lapply(seq_len(nrow(df)), function(i) vapply(df, function(col) fmt(col)[i], ""))
  apa_table_string(number, title, headers = html_esc(colnames(df)), rows = rows, note = note)
}
  fig <- function(key) {
    i <- match(key, spec_keys)
    if (is.na(i)) return("")
    s <- specs[[i]]
    tryCatch(html_figure(sprintf("Figure %d", i), s$caption, png_data_uri(s$draw, width = s$width %||% 7, height = s$height %||% 6)),
             error = function(e) "")
  }

  head <- c(
    "<!DOCTYPE html><html><head>",
    '<meta charset="UTF-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    "<title>Cleome — Network Analysis Report</title>",
    paste0("<style>", REPORT_CSS, "</style>"),
    "</head><body>",
    "<h1>Network Analysis Report</h1>",
    sprintf('<div class="meta">%s &middot; %s &middot; N = %s, %s variables</div>',
            html_esc(rv$data_name %||% "Dataset"), format(Sys.Date(), "%d %B %Y"), html_esc(p$n %||% "?"), html_esc(p$p %||% "?"))
  )

  # ── Network summary ────────────────────────────────────────────────────────
  if ("summary" %in% secs) {
    wm <- rv$weight_matrix
    rows <- list(c("Estimation method", html_esc(method_lbl)),
                 c("Sample size (<i>N</i>)", html_esc(p$n %||% "?")), c("Number of nodes", html_esc(p$p %||% "?")))
    if (!is.null(wm)) {
      k <- ncol(wm); pairs <- k * (k - 1) / 2; nz <- sum(wm[upper.tri(wm)] != 0, na.rm = TRUE)
      mabs <- if (nz > 0) mean(abs(wm[upper.tri(wm)][wm[upper.tri(wm)] != 0])) else NA_real_
      rows <- c(rows, list(c("Non-zero edges / possible edges", sprintf("%d / %d", nz, pairs)),
                           c("Network density", sprintf("%.2f", nz / max(pairs, 1))),
                           c("Mean absolute edge weight", if (is.na(mabs)) "—" else sprintf("%.3f", mabs))))
    }
    body <- c(body, "<h2>Network Summary</h2>",
              apa_table_string(nt(), "Summary of the Estimated Network", c("Statistic", "Value"), rows,
                               note = "Density is the proportion of possible edges that are non-zero."),
              fig("network"))
    ref_keys <- c(ref_keys, "epskamp_qgraph")
  }

  # ── Communities ────────────────────────────────────────────────────────────
  if ("communities" %in% secs && !is.null(rv$community_membership)) {
    nodes <- rv$node_names %||% paste0("V", seq_along(rv$community_membership))
    df <- data.frame(Variable = unname(nodes), Community = rv$community_labels[rv$community_membership], stringsAsFactors = FALSE)
    body <- c(body, "<h2>Community Membership</h2>", .fr_table(df, nt(), "Community Membership of Each Variable"))
  }
