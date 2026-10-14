#' @include helpers_citation_links.R
NULL

# Publication-ready HTML building blocks, shared by the in-app summary tables
# (copy straight into Word) and every downloadable HTML report.
#
# Design goals: plain, print-friendly, APA 7 conventions (bold "Table N", italic
# title, horizontal rules only, italic "Note."), embedded figures, and every
# "Author (Year)" hyperlinked to its DOI. No decoration for its own sake.

REPORT_CSS <- "
  @page { margin: 2.2cm; }
  body { font-family: 'Times New Roman', Times, Georgia, serif; font-size: 12pt; line-height: 1.5;
         color: #111; max-width: 820px; margin: 2rem auto; padding: 0 1.25rem; }
  h1 { font-size: 20pt; margin: 0 0 .15em; font-weight: 700; }
  h2 { font-size: 14pt; margin: 1.6em 0 .4em; font-weight: 700; border-bottom: 1px solid #999; padding-bottom: .15em; }
  h3 { font-size: 12pt; margin: 1.2em 0 .3em; font-style: italic; font-weight: 700; }
  p  { margin: .4em 0 .7em; text-align: justify; }
  .meta { color: #444; font-size: 10.5pt; margin-bottom: 1.2em; }
  a { color: #1a4f8b; text-decoration: none; } a:hover { text-decoration: underline; }
  .apa-table { margin: 1.1em 0 1.3em; page-break-inside: avoid; }
  .apa-table .apa-num { font-weight: 700; margin: 0; }
  .apa-table .apa-title { font-style: italic; margin: 0 0 .35em; }
  .apa-table table { border-collapse: collapse; }
  .apa-table thead tr { border-top: 1.5px solid #000; border-bottom: 1px solid #000; }
  .apa-table tbody tr:last-child { border-bottom: 1.5px solid #000; }
  .apa-table th, .apa-table td { padding: 3px 16px 3px 0; text-align: left; vertical-align: top; }
  .apa-table th:first-child, .apa-table td:first-child { padding-left: 2px; }
  .apa-table .apa-note { font-size: 10pt; margin: .4em 0 0; text-align: left; }
  figure { margin: 1.2em 0 1.6em; page-break-inside: avoid; }
  figure .fig-num { font-weight: 700; margin: 0; }
  figure .fig-title { font-style: italic; margin: 0 0 .4em; }
  figure img { max-width: 100%; height: auto; display: block; }
  figure .fig-note { font-size: 10pt; margin: .35em 0 0; text-align: left; }
  blockquote { margin: .6em 0 .9em; padding: .5em 1em; border-left: 3px solid #999; background: #f6f6f6; font-size: 11.5pt; }
  ul.refs { list-style: none; padding-left: 1.8em; text-indent: -1.8em; }
  ul.refs li { margin: 0 0 .45em; font-size: 11pt; }
  .draft { font-size: 10pt; color: #555; border-top: 1px solid #ccc; margin-top: 2em; padding-top: .6em; }
  table.plain { border-collapse: collapse; margin: .5em 0 1em; }
  table.plain td, table.plain th { padding: 2px 14px 2px 0; text-align: left; }
"

html_esc <- function(x) htmltools::htmlEscape(as.character(x))

#' Format a number for a table cell (APA: no leading zero for values bounded by 1 is
#' a style choice left to the author; here plain fixed decimals).
fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "—", formatC(x, format = "f", digits = digits))
}

#' APA-7 table as an HTML string (self-contained; inline styles so it survives paste).
#'   headers: character vector; rows: list of character vectors (already formatted).
#'   Cells in `rows` and `note` may contain simple HTML (e.g. <i>M</i>); use html_esc() upstream for data.
apa_table_string <- function(number, title, headers, rows, note = NULL, inline_style = TRUE) {
  st <- function(x) if (inline_style) x else ""
  th <- paste0(vapply(headers, function(h)
    sprintf('<th style="%s">%s</th>', st("text-align:left;padding:3px 16px 3px 2px;font-weight:normal;"), h), ""), collapse = "")
  body <- paste0(vapply(seq_along(rows), function(i) {
    last <- i == length(rows)
    tds <- paste0(vapply(seq_along(rows[[i]]), function(j)
      sprintf('<td style="%s">%s</td>', st(if (j == 1) "padding:3px 16px 3px 2px;text-align:left;" else "padding:3px 16px 3px 0;text-align:left;"), rows[[i]][j]), ""), collapse = "")
    sprintf('<tr style="%s">%s</tr>', st(if (last) "border-bottom:1.5px solid #000;" else ""), tds)
  }, ""), collapse = "")
  sprintf(
    paste0('<div class="apa-table" style="%s">',
           '<p class="apa-num" style="%s">%s</p><p class="apa-title" style="%s">%s</p>',
           '<table style="%s"><thead><tr style="%s">%s</tr></thead><tbody>%s</tbody></table>%s</div>'),
    st("font-family:\'Times New Roman\',Times,serif;font-size:12pt;color:#000;margin:1em 0;"),
    st("font-weight:bold;margin:0;"), html_esc(number),
    st("font-style:italic;margin:0 0 .3em;"), title,
    st("border-collapse:collapse;"),
    st("border-top:1.5px solid #000;border-bottom:1px solid #000;"),
    th, body,
    if (!is.null(note)) sprintf('<p class="apa-note" style="%s"><i>Note.</i> %s</p>', st("font-size:10pt;margin:.4em 0 0;"), note) else ""
  )
}

#' Encode a base-graphics/ggplot drawing function as an embedded PNG data URI.
#' 300 dpi keeps a self-contained HTML report a sensible size; full-resolution
#' and vector copies come from the figure bundle / each page's own downloads.
png_data_uri <- function(draw, width = 7, height = 5, res = 300) {
  f <- tempfile(fileext = ".png"); on.exit(unlink(f), add = TRUE)
  ok <- tryCatch({
    save_figure(f, draw, width = width, height = height, fmt = "png", dpi = res)
    TRUE
  }, error = function(e) FALSE)
  if (!ok || !file.exists(f) || file.size(f) == 0) return(NULL)
  paste0("data:image/png;base64,", base64enc_file(f))
}

base64enc_file <- function(path) {
  if (requireNamespace("base64enc", quietly = TRUE)) return(base64enc::base64encode(path))
  jsonlite::base64_enc(readBin(path, "raw", file.size(path)))
}

html_figure <- function(number, title, uri, note = NULL) {
  if (is.null(uri)) return("")
  sprintf('<figure><p class="fig-num">%s</p><p class="fig-title">%s</p><img src="%s" alt="%s">%s</figure>',
          html_esc(number), title, uri, html_esc(paste(number, gsub("<[^>]+>", "", title))),
          if (!is.null(note)) sprintf('<p class="fig-note"><i>Note.</i> %s</p>', note) else "")
}

#' Hyperlinked, alphabetical reference list for a set of REFS keys.
html_reference_list <- function(keys) {
  keys <- intersect(unique(keys), names(REFS))
  if (length(keys) == 0) return("")
  labels <- vapply(keys, function(k) REFS[[k]][1], "")
  keys <- keys[order(tolower(labels))]
  items <- vapply(keys, function(k) {
    r <- REFS[[k]]
    lab <- html_esc(sub(" — ", ". ", r[1]))
    if (is.na(r[2])) sprintf("<li>%s</li>", lab)
    else sprintf('<li>%s <a href="%s">%s</a></li>', lab, r[2], html_esc(r[2]))
  }, "")
  paste0('<h2>References</h2><ul class="refs">', paste(items, collapse = ""), "</ul>")
}

#' Complete standalone HTML document.
report_document <- function(title, body, subtitle = NULL, ref_keys = NULL, footer = TRUE) {
  refs <- if (!is.null(ref_keys)) html_reference_list(ref_keys) else ""
  paste0(
    '<!DOCTYPE html><html lang="en"><head><meta charset="UTF-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    "<title>", html_esc(title), "</title><style>", REPORT_CSS, "</style></head><body>",
    "<h1>", html_esc(title), "</h1>",
    if (!is.null(subtitle)) paste0('<div class="meta">', subtitle, "</div>") else "",
    body, refs,
    if (footer) paste0('<p class="draft">Generated with Cleome on ', format(Sys.Date(), "%d %B %Y"),
                       ". Machine-generated draft: verify every value and add your own interpretation before submission.</p>") else "",
    "</body></html>"
  )
}
