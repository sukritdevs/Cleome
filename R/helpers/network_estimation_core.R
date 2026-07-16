# ── Shared network-estimation core ──────────────────────────────────────────
#
# Non-reactive, reusable "fit a network" function, extracted from
# mod_estimation.R's `run_estimation` observer so the exact same fitting
# logic can be shared between Step 3 (single network) and the Batch Networks
# module (one network per selected preset, same method/settings).
#
# `extract_weight_matrix()` — which turns a fitted result + method name into
# a plain weight matrix — is intentionally left where it already lived, in
# mod_estimation.R. Everything in this app is sourced into one global
# environment (see app.R's source() block), so cross-file function calls
# already work this way throughout the codebase; moving it here was not
# necessary and would only add risk to a previously-verified file.
#
# ── Behavioural note (one disclosed, necessary deviation) ──────────────────
# The original inline switch()'s `bggm` branch used
#   showNotification(...); return()
# to abort the *enclosing observer* immediately when the BGGM package is
# missing. A bare `return()` inside a standalone top-level function can only
# return from that function itself, not from its caller — it is impossible
# to preserve that non-local exit while extracting this into a real,
# reusable function. It has been converted to `stop(<same message text>)`,
# which is caught by the caller's existing
#   tryCatch(..., error = function(e) showNotification(paste("Estimation
#   error:", e$message), type = "error", duration = NULL))
# The functional outcome for Step 3 is effectively identical: estimation
# aborts, an error-type notification is shown, and rv$network_object /
# rv$weight_matrix stay NULL. Only the exact notification text differs
# (gains an "Estimation error: " prefix) and the post-switch
# `incProgress(0.4, "Finalising…")` step now executes instead of being
# skipped (a purely cosmetic progress-bar difference — every other error
# path in the original observer already fell through to that same
# "Finalising…" step). This conversion is also required for the Batch
# module: a `stop()` is a catchable error its own per-preset tryCatch can
# collect and report ("Failed: 'X' — Bayesian GGM requires..."), whereas the
# original silent-NULL-return pattern would have looked like a silent,
# confusing success with no fitted network.
#
# @param df      Data frame of numeric variables to fit a network on.
# @param method  One of "ebicglasso", "pcor", "ising", "mgm", "cor", "bggm".
# @param params  Plain list of method-specific parameters, mirroring exactly
#                what the original switch() branches read from input$/rv$:
#   gamma, cor_type_ebic, nlambda   — ebicglasso (bootnet::estimateNetwork)
#   alpha_pcor                      — pcor (bootnet::estimateNetwork)
#   ising_rule, missing_method      — ising (missing_method drives the same
#                                      "already-imputed vs needs listwise
#                                      deletion" branch as before)
#   mgm_k, var_manifest             — mgm (var_manifest used for per-column
#                                      type/level detection, same as before)
#   bggm_iter                       — bggm (BGGM::explore)
#   missing_arg                     — "listwise"/"pairwise", passed straight
#                                      through to ebicglasso/pcor's `missing=`
#
# @return The fitted network object (same class/shape per method as before
#         extraction): a bootnet `estimateNetwork` object for ebicglasso/
#         pcor/cor, an IsingFit fit for ising, an mgm::mgm fit for mgm, or a
#         BGGM::explore fit for bggm.
estimate_network_core <- function(df, method, params) {
  switch(method,

    ebicglasso = {
      incProgress(0.4, message = "Running EBICglasso…")
      bootnet::estimateNetwork(
        df,
        default   = "EBICglasso",
        corMethod = params$cor_type_ebic,
        tuning    = params$gamma,
        nlambda   = params$nlambda,
        missing   = params$missing_arg
      )
    },

    pcor = {
      incProgress(0.4, message = "Running partial correlations…")
      bootnet::estimateNetwork(
        df,
        default   = "pcor",
        threshold = params$alpha_pcor,
        missing   = params$missing_arg
      )
    },

    ising = {
      incProgress(0.4, message = "Running Ising model…")
      # IsingFit cannot handle NAs — require complete data
      if (any(is.na(df))) {
        if (isTRUE(params$missing_method == "mice_pmm") ||
            isTRUE(params$missing_method == "mice_cart") ||
            isTRUE(params$missing_method == "missforest") ||
            isTRUE(params$missing_method == "mean")) {
          # data_processed should already be complete — use it (already assigned to df above)
        } else {
          showNotification(
            "Ising model requires complete data. Applying listwise deletion automatically. Apply mice or missForest in Step 1 for less data loss.",
            type = "warning", duration = 8
          )
          df <- df[complete.cases(df), , drop = FALSE]
        }
      }
      mat <- as.matrix(df)
      mode(mat) <- "integer"
      fit <- IsingFit::IsingFit(mat, AND = (params$ising_rule == "AND"),
                                plot = FALSE, progressbar = FALSE)
      fit
    },

    mgm = {
      incProgress(0.4, message = "Running MGM…")
      # mgm rejects Inf/-Inf — convert to NA (mgm handles NA via pairwise deletion)
      for (col in colnames(df)) {
        df[[col]] <- ifelse(is.infinite(df[[col]]), NA_real_, df[[col]])
      }
      var_manifest <- params$var_manifest
      types <- if (!is.null(var_manifest)) {
        sapply(colnames(df), function(v) {
          t <- var_manifest[[v]]$type
          switch(t %||% "continuous", continuous="g", ordinal="g", binary="b", categorical="c", "g")
        })
      } else rep("g", ncol(df))
      levels <- sapply(colnames(df), function(v) {
        if (types[v] %in% c("b", "c")) length(unique(na.omit(df[[v]]))) else 1
      })
      mgm::mgm(data = as.matrix(df), type = types, level = levels,
               k = params$mgm_k, verbatim = FALSE)
    },

    cor = {
      incProgress(0.4, message = "Computing correlations…")
      bootnet::estimateNetwork(df, default = "cor", corMethod = "cor")
    },

    bggm = {
      if (!requireNamespace("BGGM", quietly = TRUE)) {
        stop("Bayesian GGM requires the 'BGGM' package, which is not installed. Install it with install.packages('BGGM') or choose a different method.")
      }
      incProgress(0.4, message = "Running Bayesian GGM…")
      BGGM::explore(df, iter = params$bggm_iter)
    }
  )
}
