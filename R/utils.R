# ── Shared utilities — sourced first in app.R before any module ───────────────

# Null-coalescing: return `a` if non-NULL, else `b`
`%||%` <- function(a, b) if (!is.null(a)) a else b

# Null-or-empty coalescing: return `a` if non-NULL and non-"", else `b`
`%||ne%` <- function(a, b) if (!is.null(a) && !identical(a, "")) a else b

# Community / group colour palette used throughout the app
APP_PALETTE <- c("#3498db", "#27ae60", "#e74c3c", "#9b59b6", "#e67e22", "#1abc9c")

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
