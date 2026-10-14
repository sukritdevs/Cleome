#' @include helpers_batch_core.R
NULL

dl_date <- function() format(Sys.Date(), "%Y-%m-%d")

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
