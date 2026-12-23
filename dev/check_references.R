# Builds inst/extdata/references.json from Crossref, so that the reference list in the APA
# Word report is each publisher's registered record, not something typed from memory.
#   Rscript dev/check_references.R          needs an internet connection; about a minute
# Records already in the file (same DOI) are kept, so only new or changed DOIs are fetched.

suppressWarnings(suppressMessages(pkgload::load_all(".", quiet = TRUE)))
out_path <- "inst/extdata/references.json"
existing <- if (file.exists(out_path)) jsonlite::fromJSON(out_path, simplifyVector = FALSE) else list()

fetch <- function(doi) {
  for (attempt in 1:5) {
    found <- tryCatch(jsonlite::fromJSON(paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE)),
                                         simplifyVector = FALSE)$message, error = function(e) NULL)
    if (!is.null(found)) return(found)
    Sys.sleep(attempt)     # Crossref asks clients to back off
  }
  NULL
}
record <- function(m) {
  # [[ ]] not $: $ matches partially, and m$issue would return the "issued" date.
  year <- (m[["published-print"]] %||% m[["issued"]])[["date-parts"]][[1]][[1]]
  decode <- function(x) xml2::xml_text(xml2::read_html(paste0("<p>", x %||% "", "</p>")))
  list(doi = tolower(m$DOI), year = year, type = m$type %||% "",
       authors = lapply(m$author %||% list(), function(a) list(family = a$family %||% a$name %||% "", given = a$given %||% "")),
       title = decode(m[["title"]][[1]]), journal = decode(if (length(m[["container-title"]])) m[["container-title"]][[1]] else ""),
       volume = m[["volume"]] %||% "", issue = m[["issue"]] %||% "", pages = m[["page"]] %||% m[["article-number"]] %||% "",
       publisher = m[["publisher"]] %||% "")
}

records <- list(); missing <- character(0)
for (key in names(REFS)) {
  url <- REFS[[key]][2]
  if (!grepl("doi.org/", url, fixed = TRUE)) next
  doi <- tolower(sub(".*doi.org/", "", url))
  cached <- existing[[key]]
  if (!is.null(cached) && identical(cached$doi, doi)) { records[[key]] <- cached; next }
  m <- fetch(doi)
  if (is.null(m)) { missing <- c(missing, key); next }
  records[[key]] <- record(m)
  cat(sprintf("%-28s %s (%s)\n", key, records[[key]]$authors[[1]]$family %||% "?", records[[key]]$year))
}
jsonlite::write_json(records, out_path, auto_unbox = TRUE, pretty = TRUE)
cat(length(records), "records written to", out_path, if (length(missing)) paste("; not found:", paste(missing, collapse = ", ")) else "", "\n")
