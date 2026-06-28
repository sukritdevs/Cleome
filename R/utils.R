# ── Shared utilities — sourced first in app.R before any module ───────────────

# Null-coalescing: return `a` if non-NULL, else `b`
`%||%` <- function(a, b) if (!is.null(a)) a else b

# Null-or-empty coalescing: return `a` if non-NULL and non-"", else `b`
`%||ne%` <- function(a, b) if (!is.null(a) && !identical(a, "")) a else b

# Community / group colour palette used throughout the app
APP_PALETTE <- c("#3498db", "#27ae60", "#e74c3c", "#9b59b6", "#e67e22", "#1abc9c")
