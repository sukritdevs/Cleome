
#' Builds the "Moderator variable" selectizeInput choices, grouped into two
#' optgroups so a demographic/excluded variable is easy to find in a long
#' variable list rather than sitting unlabeled in one flat alphabetical
#' dropdown: variables currently included in Step 3's network analysis
#' first, then every other imported variable (the ones a user would
#' typically want as a moderator precisely BECAUSE they excluded them from
#' the network itself — e.g. gender, age group). A named list of character
#' vectors is Shiny's documented way to render `<optgroup>` labels in a
#' select/selectize input.
#'
#' @param df_all All imported variables' data.frame (e.g.
#'   rv$data_processed %||% rv$data) — only its column names are used.
#' @param var_manifest rv$var_manifest, or NULL. Each entry's `$include`
#'   flag determines the grouping; if NULL (e.g. before Step 1's type
#'   detection has run), every variable falls into a single ungrouped list.
#' @return Either a named list of two character vectors (for
#'   selectizeInput's optgroup display) or a plain character vector if
#'   grouping isn't possible/meaningful.
mod_moderator_choices <- function(df_all, var_manifest) {
  all_vars <- colnames(df_all)
  if (is.null(var_manifest) || length(var_manifest) == 0) return(all_vars)

  included <- names(Filter(function(v) isTRUE(v$include), var_manifest))
  included <- intersect(included, all_vars)
  other    <- setdiff(all_vars, included)

  if (length(included) == 0 || length(other) == 0) return(all_vars)  # nothing to usefully split

  list(
    "Included in network analysis (Estimate)" = included,
    "Other imported variables"              = other
  )
}

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })

    fit_result   <- reactiveVal(NULL)
    fit_error    <- reactiveVal(NULL)
    fit_running  <- reactiveVal(FALSE)

    observeEvent(input$run_mod, {
      req(input$mod_vars, input$mod_moderator)
      # Same reasoning as the UI-build block above — must match, or picking
      # an excluded-from-network variable (e.g. gender) as moderator would
      # subscript-error here since it wouldn't exist in rv$analysis_data.
      df_all <- rv$data_processed %||% rv$data

      net_vars <- setdiff(input$mod_vars, input$mod_moderator)
      if (length(net_vars) < 3) {
        showNotification("Select at least 3 network variables (other than the moderator).",
                          type = "error")
        return()
      }
      all_vars <- c(net_vars, input$mod_moderator)
      df <- df_all[, all_vars, drop = FALSE]
      df <- df[complete.cases(df), , drop = FALSE]
      if (nrow(df) < 30) {
        showNotification("Fewer than 30 complete cases available — moderated networks need a reasonably large sample.",
                          type = "error", duration = NULL)
        return()
      }

      # type/level derivation deliberately mirrors the SAME g/b/c convention
      # already used (and already proven working on this project's actual
      # target R installs) by estimate_network_core()'s "mgm" branch
      # (R/helpers/network_estimation_core.R) and mod_predictability.R/
      # mod_batch.R's mgm calls — kept identical here rather than diverging,
      # so the same variable is never typed differently depending on which
      # tab happens to call mgm().
      vm <- rv$var_manifest
      types <- sapply(colnames(df), function(v) {
        t <- if (!is.null(vm)) vm[[v]]$type %||% "continuous" else "continuous"
        switch(t, continuous = "g", ordinal = "g", binary = "b", categorical = "c", "g")
      })
      levels <- sapply(colnames(df), function(v) {
        if (types[v] %in% c("b", "c")) length(unique(na.omit(df[[v]]))) else 1
      })

      fit_running(TRUE); fit_error(NULL)
      shinyjs::disable("run_mod")
      showNotification("Fitting moderated network…", id = "mod_fit_msg", duration = NULL, type = "message")

      removeNotification("mod_fit_msg")
      fit_running(FALSE)
      shinyjs::enable("run_mod")
    }
    )
