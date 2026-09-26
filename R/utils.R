# ── Shared utilities — sourced first in app.R before any module ───────────────

# Null-coalescing: return `a` if non-NULL, else `b`
`%||%` <- function(a, b) if (!is.null(a)) a else b

# Null-or-empty coalescing: return `a` if non-NULL and non-"", else `b`
`%||ne%` <- function(a, b) if (!is.null(a) && !identical(a, "")) a else b

# Community / group colour palette used throughout the app
APP_PALETTE <- c("#3B4C77", "#27ae60", "#e74c3c", "#9b59b6", "#e67e22", "#1abc9c")

# Colorblind-safe palette (Okabe & Ito, 2008) — used wherever a genuinely
# colorblind-safe alternative is offered (centrality/bridge ladder plots,
# network node/community colouring, and positive/negative edge colouring).
# Named so callers can pick specific hues (e.g. CB_SAFE_PALETTE[["blue"]])
# as well as index into it positionally for multi-group palettes.
CB_SAFE_PALETTE <- c(
  blue           = "#0072B2",
  orange         = "#E69F00",
  bluish_green   = "#009E73",
  vermillion     = "#D55E00",
  reddish_purple = "#CC79A7",
  sky_blue       = "#56B4E9",
  yellow         = "#F0E442",
  black          = "#000000"
)

# Round only the numeric columns of a data frame. base::round() errors on a
# data.frame that has any character column (e.g. the "Node" column of the
# centrality table), which silently broke the CSV / Excel / LaTeX / ZIP exports.
round_numeric_cols <- function(df, digits = 3) {
  df <- as.data.frame(df)
  num <- vapply(df, is.numeric, logical(1))
  df[num] <- lapply(df[num], round, digits = digits)
  df
}

# Wrap a downloadHandler content function so a failure is reported to the user
# (and the server log) instead of the browser silently receiving an empty or
# broken file. The original error is re-raised so Shiny still aborts the download.
safe_download <- function(fn, label = "Download") {
  function(file) {
    tryCatch(fn(file), error = function(e) {
      if (inherits(e, "shiny.silent.error")) {
        # a req() failed: the results this file is built from don't exist yet
        try(shiny::showNotification(sprintf("%s: nothing to download yet — run this analysis first.", label),
                                    type = "warning", duration = 6), silent = TRUE)
        stop(e)
      }
      message(sprintf("[%s] %s", label, conditionMessage(e)))
      try(shiny::showNotification(sprintf("%s failed: %s", label, conditionMessage(e)),
                                  type = "error", duration = 12), silent = TRUE)
      stop(e)
    })
  }
}


# ── Node labels ───────────────────────────────────────────────────────────────
# rv$node_names is a named character vector: names = data column names, values =
# the display labels chosen on the Import page. Results are computed on the raw
# column names; anything shown to the user or exported should use the labels.
node_label_map <- function(rv) {
  nn <- tryCatch(rv$node_names, error = function(e) NULL)
  if (is.null(nn) || is.null(names(nn))) return(NULL)
  setNames(as.character(nn), names(nn))
}

relabel_nodes <- function(x, map) {
  if (is.null(map) || length(x) == 0) return(x)
  i <- match(x, names(map))
  ifelse(is.na(i), x, unname(map[i]))
}

#' A named numeric vector (names = raw column names) re-keyed by display label.
relabel_named_vector <- function(v, map) {
  if (is.null(v)) return(v)
  names(v) <- relabel_nodes(names(v), map)
  v
}
