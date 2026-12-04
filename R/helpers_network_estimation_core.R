#' @include helpers_variable_presets.R
NULL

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
#                                      type/level detection)
#   mgm_rule, mgm_criterion,        — mgm (optional; default "AND"/"EBIC"/0.25
#   mgm_tuning                        if absent, so pre-existing callers that
#                                      only pass mgm_k keep working)
#   bggm_iter                       — bggm (BGGM::explore)
#   missing_arg                     — "listwise"/"pairwise", passed straight
#                                      through to ebicglasso/pcor's `missing=`
#
# @return The fitted network object: a bootnet `estimateNetwork` object
#         (bootnetResult) for ebicglasso / pcor / cor / **mgm**, an IsingFit
#         fit for ising, or a BGGM::explore fit for bggm. MGM now goes through
#         bootnet::estimateNetwork(default = "mgm") rather than mgm::mgm()
#         directly, so its result is a genuine bootnetResult that Step 5's
#         bootnet::bootnet() / corStability() can resample (previously the raw
#         mgm fit could not be, and Step 5 hard-blocked it).

# ── Map variable-manifest types to mgm's type/level vectors ────────────────
# Shared by estimate_network_core()'s mgm arm, the Predictability module, and
# the Batch tool so all three agree on how manifest types become mgm codes.
#
#   continuous / ordinal -> "g", level 1   (ordinal treated as Gaussian)
#   binary               -> "c", level 2   (NOT "b" — mgm's "b" requires the
#                                           column already be a factor and
#                                           throws "Provided levels not equal
#                                           to levels in data" on a plain 0/1
#                                           numeric; "c"/2 is what bootnet's
#                                           mgm default auto-detects anyway and
#                                           is what enables binarySign)
#   categorical          -> "c", level = n distinct non-NA values
#   unknown / no manifest -> "g", level 1
#
# Returns list(type, level, n_multilevel_cat) where n_multilevel_cat counts
# "c" columns with >2 levels — those edges have no defined sign in mgm, which
# downstream modules surface as a caveat.
mgm_type_level <- function(df, var_manifest = NULL) {
  cols <- colnames(df)
  type <- vapply(cols, function(v) {
    t <- if (!is.null(var_manifest)) var_manifest[[v]]$type else NULL
    switch(t %||% "continuous",
           continuous = "g", ordinal = "g", binary = "c", categorical = "c",
           # TODO: manifest "count" -> "p" (Poisson) once the import module
           # exposes a count type; no UI for it today.
           "g")
  }, character(1))
  level <- vapply(cols, function(v) {
    if (identical(type[[v]], "c")) {
      max(2L, length(unique(stats::na.omit(df[[v]]))))
    } else 1L
  }, integer(1))
  names(type) <- names(level) <- cols
  list(type = unname(type), level = unname(level),
       n_multilevel_cat = sum(type == "c" & level > 2L))
}

estimate_network_core <- function(df, method, params) {
  switch(method,

    ebicglasso = {
      shiny::incProgress(0.4, message = "Running EBICglasso…")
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
      shiny::incProgress(0.4, message = "Running partial correlations…")
      # bootnet_pcor() has TWO distinct parameters (see ?bootnet::estimateNetwork):
      # `threshold` (a fixed-magnitude cutoff, "threshold all absolute edges
      # below this value" — default 0, i.e. no thresholding) and `alpha`
      # ("Significance level to test at", only actually applied when
      # threshold = "sig"). The UI's own label/description for this
      # parameter ("Alpha threshold (α)... Edges with p > α are set to
      # zero. The standard α = 0.05 is recommended.") promises the SECOND
      # behaviour (a significance-based filter) — passing the value into
      # `threshold` alone (the old code here) instead silently applied a
      # 0.05 MAGNITUDE cutoff and never tested significance at all, on every
      # partial-correlation network this app has ever estimated.
      bootnet::estimateNetwork(
        df,
        default   = "pcor",
        threshold = "sig",
        alpha     = params$alpha_pcor,
        missing   = params$missing_arg
      )
    },

    ising = {
      shiny::incProgress(0.4, message = "Running Ising model…")
      # IsingFit cannot handle NAs — require complete data
      if (any(is.na(df))) {
        if (isTRUE(params$missing_method == "mice_pmm") ||
            isTRUE(params$missing_method == "mice_cart") ||
            isTRUE(params$missing_method == "missforest") ||
            isTRUE(params$missing_method == "mean")) {
          # data_processed should already be complete — use it (already assigned to df above)
        } else {
          shiny::showNotification(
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
      shiny::incProgress(0.4, message = "Running MGM…")
      # mgm rejects Inf/-Inf — convert to NA (dropped listwise below)
      for (col in colnames(df)) {
        df[[col]] <- ifelse(is.infinite(df[[col]]), NA_real_, df[[col]])
      }
      tl <- mgm_type_level(df, params$var_manifest)

      # mgm requires every categorical ("c") column be integer-coded 0..k-1.
      # Catch a mis-coded column here with a clear message instead of letting
      # mgm/bootnet throw a cryptic "Provided levels not equal to levels in data".
      cat_idx <- which(tl$type == "c")
      for (j in cat_idx) {
        x <- stats::na.omit(df[[colnames(df)[j]]])
        if (length(x) && (any(x != as.integer(x)) || min(x) != 0 ||
                          !setequal(sort(unique(x)), seq_len(tl$level[j]) - 1))) {
          stop(sprintf(
            "MGM: categorical variable '%s' must be integer-coded 0,1,…,%d with no gaps. Recode it in Step 1 (or mark it continuous) and re-estimate.",
            colnames(df)[j], tl$level[j] - 1))
        }
      }

      # bootnet's mgm default only supports missing = "listwise" / "stop"
      # (not "pairwise"). Warn when that actually drops rows.
      if (anyNA(df)) {
        shiny::showNotification(
          "MGM: rows with missing values are dropped (listwise) so the network stays bootstrap-compatible. Impute with mice / missForest in Step 1 to retain them.",
          type = "warning", duration = 8
        )
      }

      # Route through bootnet::estimateNetwork() (not mgm::mgm() directly) so
      # the result is a genuine bootnetResult: Step 5's bootnet::bootnet() /
      # corStability() can then resample it. bootnet_mgm() returns a $graph
      # that is already signed where a sign is defined (Gaussian–Gaussian and
      # 0/1 binary edges); multi-level categorical edges keep positive
      # magnitude and are flagged in $edgeColors.
      bootnet::estimateNetwork(
        df,
        default   = "mgm",
        type      = tl$type,
        level     = tl$level,
        criterion = params$mgm_criterion %||% "EBIC",
        tuning    = params$mgm_tuning    %||% 0.25,
        order     = params$mgm_k         %||% 2,
        rule      = params$mgm_rule      %||% "AND",
        missing   = "listwise",
        verbose   = FALSE
      )
    },

    cor = {
      shiny::incProgress(0.4, message = "Computing correlations…")
      bootnet::estimateNetwork(df, default = "cor", corMethod = "cor")
    },

    bggm = {
      if (!requireNamespace("BGGM", quietly = TRUE)) {
        stop("Bayesian GGM requires the 'BGGM' package, which is not installed. Install it with install.packages('BGGM') or choose a different method.")
      }
      shiny::incProgress(0.4, message = "Running Bayesian GGM…")
      BGGM::explore(df, iter = params$bggm_iter)
    }
  )
}
