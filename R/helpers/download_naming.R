
dl_date <- function() format(Sys.Date(), "%Y-%m-%d")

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

table_number_for_key <- function(rv, key) {
  ok <- vapply(TABLE_KEYS, function(k) isTRUE(tryCatch(TABLE_AVAILABLE[[k]](rv), error = function(e) FALSE)),
               logical(1))
  if (!isTRUE(ok[[key]] %||% FALSE)) return(NA_integer_)
  which(TABLE_KEYS[ok] == key)
}
