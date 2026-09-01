# Replication script builder.
#
# Builds a runnable R script that reproduces exactly what has been done in the
# current session: only the analyses that have actually been run are included,
# with the parameter values that were in force (estimation settings, bootstrap
# sizes, community algorithm and its settings, plot settings, comparison and
# DAG settings, ...). Everything comes from `rv`:
#   rv$estimation_params, rv$var_manifest, rv$viz_display_settings,
#   rv$centrality_display_settings, rv$bridge_display_settings,
#   rv$community_* , rv$boot_accuracy / rv$boot_stability, rv$analysis_params
#   (recorded by each module when it runs, see record_analysis()), the DAG
#   fields, and the decision log.

#' Record the parameters an analysis was run with, for the replication script.
record_analysis <- function(rv, key, params) {
  cur <- shiny::isolate(rv$analysis_params) %||% list()
  cur[[key]] <- params
  rv$analysis_params <- cur
  invisible(NULL)
}
.rs_section <- function(n, title) sprintf("# ---- %s. %s %s\n", n, title, strrep("-", max(3, 62 - nchar(title))))

  add("# Cleome: R replication script\n",
      "# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n",
      "# Dataset: ", rv$data_name %||% "(unnamed)", "  |  Method: ", method %||% "no network estimated yet",
      "  |  N = ", p$n %||% "?", ", p = ", p$p %||% "?", "\n",
      "# Only the analyses run in the app session are included, with the settings that were used.\n",
      "# Every value below (including plot settings) is taken from the session; edit as needed.\n\n")
  add(switch(mm,
    mean = paste0("for (v in names(df)) if (is.numeric(df[[v]])) df[[v]][is.na(df[[v]])] <- mean(df[[v]], na.rm = TRUE)   # mean substitution\n\n"),
    mice_pmm = paste0("imp <- mice::mice(df, m = ", rv$mice_m %||% 5, ", method = \"pmm\", seed = ", seed, ", printFlag = FALSE)   # multiple imputation (PMM)\n",
                      "df  <- mice::complete(imp, 1)   # the app estimates on the first completed dataset", if (identical(rv$mi_pool_mode, "pooled")) " (pooled mode: repeat for 1..m and average the edge weights)" else "", "\n\n"),
    mice_cart = paste0("imp <- mice::mice(df, m = ", rv$mice_m %||% 5, ", method = \"cart\", seed = ", seed, ", printFlag = FALSE)   # multiple imputation (CART)\n",
                       "df  <- mice::complete(imp, 1)\n\n"),
    missforest = "imp <- missForest::missForest(df); df <- imp$ximp   # random-forest imputation\n\n",
    listwise = "df <- df[complete.cases(df), ]   # listwise deletion\n\n",
    "# pairwise deletion: handled inside estimateNetwork() via missing = \"pairwise\"\n\n"))
