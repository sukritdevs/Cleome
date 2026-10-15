#' @include helpers_batch_core.R
NULL

# ── Shared download-filename helpers ────────────────────────────────────────
#
# Every download button in the app (~60 across 14 modules) used to build its
# own filename ad hoc, which had drifted into three incompatible styles side
# by side: "centrality_2026-07-20.png", "CentralityComparison_GroupA_vs_
# GroupB_2026-07-20.png", and the Step 11 bundle's bare "Figure 1.png". Per
# an explicit user choice, every download now uses ONE of three tiers of the
# same underlying convention:
#
#   fig_filename(rv, key, desc, ext)
#     -> "Figure <n> - <Description> (<date>).<ext>"
#     For the app's core single-network "manuscript figures" (network plot,
#     centrality, edge accuracy, edge difference, stability, bridge,
#     predictability, DAG). <n> comes from fig_number_for_key(), which uses
#     the EXACT SAME gating/order as mod_reporting.R's
#     build_report_figure_specs() — so downloading, say, the centrality plot
#     directly from Step 6 and downloading it again inside the Step 11
#     figure bundle always produce the identical "Figure N" number. If a key
#     isn't available yet (e.g. bridge hasn't been computed), the "Figure N -"
#     prefix is simply omitted rather than guessing a number.
#
#   table_filename(rv, key, desc, ext)
#     -> "Table <n> - <Description> (<date>).<ext>"
#     Same idea for the app's core numbered tables (weight matrix,
#     centrality, bridge, communities).
#
#   plain_filename(desc, ext)
#     -> "<Description> (<date>).<ext>"
#     For anything that isn't a single fixed-position manuscript element:
#     Step 10 network-comparison outputs (each re-run can compare a
#     different pair of groups, so there's no one stable "Figure N" slot to
#     assign), Batch Networks/Full Analysis per-preset outputs, decision
#     logs, replication scripts, and the report/bundle files themselves.
#
# slugify() turns free text into a clean, LEGIBLE, natural-language filename
# component — plain words separated by ordinary spaces, not the
# Title_Case_With_Underscores convention this file used until this pass
# (per explicit user feedback: "we don't live in the 1990s where figure
# names need to have a bunch of underscores"). It still guarantees every
# filename is safe on every OS: Windows forbids `< > : " / \ | ? *`, all of
# which are stripped. Underscores are TREATED AS WORD SEPARATORS and turned
# into spaces (not left as literal underscores) — this one change is what
# fixes every existing call site across the app that builds a composite
# description out of underscore-joined literals (e.g. "Bridge_Centrality",
# "Weight_Matrix", or "Network_Comparison_" + slugify(label) + "_vs_" +
# slugify(label)) without needing to touch each of those ~60 call sites
# individually — the final slugify() pass in fig_filename()/table_filename()/
# plain_filename() below converts every one of them to natural spacing.
# Idempotent: slugifying an already-slugified string is a no-op.
slugify <- function(x) {
  x <- as.character(x %||% "")
  x <- gsub("_", " ", x)                 # underscores are word separators, not literal characters
  x <- gsub('[<>:"/\\\\|?*]', "", x)      # strip characters illegal in Windows/macOS filenames
  x <- gsub("[^A-Za-z0-9 ().,'&-]", " ", x)  # drop anything else non-filename-safe
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  if (nchar(x) == 0) return("Untitled")
  x
}

dl_date <- function() format(Sys.Date(), "%Y-%m-%d")

# ── Master figure order (must match mod_reporting.R's
# build_report_figure_specs() 1-8 exactly — see the comment at the top of
# that function) ─────────────────────────────────────────────────────────
#' NOTE on the three "dag*" keys: bnlearn hill-climbing has two genuinely
#' different presentation modes (see mod_dag.R) — a single one-shot fit,
#' shown as ONE plain plot ("dag"), or the recommended bootstrap-averaged
#' fit, shown as TWO companion figures ("dag_bic" = edges weighted by
#' arc-strength/BIC importance, "dag_direction" = edges weighted by
#' bootstrap-estimated directional probability). Exactly one of {"dag"} or
#' {"dag_bic","dag_direction"} is ever available at once (mutually exclusive
#' on rv$dag_hc_bootstrap), so their shared position in this ordered list
#' never actually produces overlapping numbers in practice. An earlier
#' version of this list had only a single "dag" key that was silently
#' pointing the APA docx / figure bundle at just ONE of the two bootstrap-
#' mode figures, undercounting what should have been 2 DAG figures whenever
#' bootstrap mode was used.
FIGURE_KEYS <- c("network", "centrality", "edge_accuracy", "edge_difference",
                  "stability", "bridge", "predictability",
                  "dag", "dag_bic", "dag_direction")

FIGURE_AVAILABLE <- list(
  network         = function(rv) !is.null(rv$weight_matrix),
  centrality      = function(rv) !is.null(rv$centrality_df),
  edge_accuracy   = function(rv) !is.null(rv$boot_accuracy),
  edge_difference = function(rv) !is.null(rv$boot_accuracy),
  stability       = function(rv) !is.null(rv$boot_stability),
  bridge          = function(rv) !is.null(rv$bridge_result),
  predictability  = function(rv) !is.null(rv$r2_values),
  dag             = function(rv) !is.null(rv$dag_adjacency) && !isTRUE(rv$dag_hc_bootstrap),
  dag_bic         = function(rv) !is.null(rv$dag_adjacency) && isTRUE(rv$dag_hc_bootstrap),
  dag_direction   = function(rv) !is.null(rv$dag_adjacency) && isTRUE(rv$dag_hc_bootstrap)
)

# ── Master table order — one possible table per core pipeline step, same
# gating as FIGURE_AVAILABLE plus "communities" (Step 7's membership table,
# which has no standalone plot download of its own). Kept as a separate list
# from FIGURE_KEYS (rather than reused as-is) because not every step's table
# and figure necessarily ship together in every future change — but today
# they happen to share identical availability checks. ─────────────────────
TABLE_KEYS <- c("weight_matrix", "centrality", "edge_accuracy", "stability",
                 "communities", "bridge", "predictability", "dag")

TABLE_AVAILABLE <- list(
  weight_matrix  = function(rv) !is.null(rv$weight_matrix),
  centrality     = function(rv) !is.null(rv$centrality_df),
  edge_accuracy  = function(rv) !is.null(rv$boot_accuracy),
  stability      = function(rv) !is.null(rv$boot_stability),
  communities    = function(rv) !is.null(rv$community_membership),
  bridge         = function(rv) !is.null(rv$bridge_result),
  predictability = function(rv) !is.null(rv$r2_values),
  dag            = function(rv) !is.null(rv$dag_adjacency)
)

#' Gap-free position of `key` among whichever FIGURE_KEYS are currently
#' available in `rv` (NA if `key` itself isn't available). Gap-free means a
#' not-yet-computed EARLIER figure doesn't leave a hole — e.g. if Bridge
#' hasn't been run, Predictability becomes Figure 6 instead of Figure 7.
fig_number_for_key <- function(rv, key) {
  ok <- vapply(FIGURE_KEYS, function(k) isTRUE(tryCatch(FIGURE_AVAILABLE[[k]](rv), error = function(e) FALSE)),
               logical(1))
  if (!isTRUE(ok[[key]] %||% FALSE)) return(NA_integer_)
  which(FIGURE_KEYS[ok] == key)
}

table_number_for_key <- function(rv, key) {
  ok <- vapply(TABLE_KEYS, function(k) isTRUE(tryCatch(TABLE_AVAILABLE[[k]](rv), error = function(e) FALSE)),
               logical(1))
  if (!isTRUE(ok[[key]] %||% FALSE)) return(NA_integer_)
  which(TABLE_KEYS[ok] == key)
}

#' "Figure <n> - <Description> (<date>).<ext>" (number prefix omitted if
#' `key` isn't currently available/recognised — e.g. called before its rv
#' field exists).
fig_filename <- function(rv, key, desc, ext) {
  n     <- fig_number_for_key(rv, key)
  n_txt <- if (is.na(n)) "" else paste0("Figure ", n, " - ")
  paste0(n_txt, slugify(desc), " (", dl_date(), ").", ext)
}

#' "Table <n> - <Description> (<date>).<ext>" (number prefix omitted if
#' `key` unavailable).
table_filename <- function(rv, key, desc, ext) {
  n     <- table_number_for_key(rv, key)
  n_txt <- if (is.na(n)) "" else paste0("Table ", n, " - ")
  paste0(n_txt, slugify(desc), " (", dl_date(), ").", ext)
}

#' "<Description> (<date>).<ext>" — no manuscript number.
plain_filename <- function(desc, ext) {
  paste0(slugify(desc), " (", dl_date(), ").", ext)
}
