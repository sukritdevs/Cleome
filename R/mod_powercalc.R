#' @include mod_diagnostics.R
NULL

#' Map a plain-language speed/accuracy preset to the powerly() Monte Carlo
#' settings that trade off runtime against precision. powerly's own package
#' defaults (samples = 30, replications = 30, boots = 10000, iterations = 10)
#' are tuned for a dedicated compute server and can run for a very long time
#' inside an interactive Shiny session, so "Quick" and "Standard" deliberately
#' scale these down; "Thorough" restores the package's own defaults for users
#' willing to let it run for longer (e.g. overnight).
power_calc_preset_settings <- function(preset = c("quick", "standard", "thorough")) {
  preset <- match.arg(preset)
  switch(preset,
    quick    = list(samples = 10, replications = 10, boots = 1000,  iterations = 5,
                    label = "Quick (rougher estimate, a few minutes)"),
    standard = list(samples = 20, replications = 20, boots = 5000,  iterations = 8,
                    label = "Standard (a better estimate, longer runtime)"),
    thorough = list(samples = 30, replications = 30, boots = 10000, iterations = 10,
                     label = "Thorough (powerly package defaults, can take a long time)")
  )
}

#' Turn a completed powerly::powerly() Method-object recommendation into a
#' plain-language interpretation, including a warning when the recommended
#' value sits exactly on the edge of the searched range — in that case the
#' true answer might lie outside the window that was searched, and the
#' honest thing to do is say so rather than silently reporting a number that
#' looks precise but may not be trustworthy. Takes only the plain numeric
#' recommendation + range (not the R6 object itself) so this stays testable
#' without the 'powerly' package installed.
power_calc_interpret_recommendation <- function(recommendation, range_lower, range_upper) {
  # powerly's own documentation only describes $recommendation in prose
  # ("The sample size recommendation(s)") without pinning down whether it is
  # a plain numeric, a named numeric, or a length-1 list — as.numeric(unlist(.))
  # normalises all three to a plain numeric vector so the rest of this
  # function doesn't need to guess the exact shape of the real R6 object.
  rec <- suppressWarnings(as.numeric(unlist(recommendation)))
  if (length(rec) == 0 || is.na(rec[1])) {
    return(list(
      n = NA_integer_,
      note = "No recommendation was returned.",
      boundary_warning = FALSE
    ))
  }
  n <- as.integer(round(rec[1]))
  at_lower <- n <= range_lower
  at_upper <- n >= range_upper
  note <- if (at_lower) {
    sprintf(
      "The recommended sample size (N = %d) sits at the LOWER edge of the range you searched (%d-%d). The true requirement may be smaller still — consider re-running with a lower range_lower to narrow it down.",
      n, range_lower, range_upper
    )
  } else if (at_upper) {
    sprintf(
      "The recommended sample size (N = %d) sits at the UPPER edge of the range you searched (%d-%d). The true requirement may be larger — consider re-running with a higher range_upper before trusting this number.",
      n, range_lower, range_upper
    )
  } else {
    sprintf(
      "Recommended sample size: N = %d (found within the searched range of %d-%d).",
      n, range_lower, range_upper
    )
  }
  list(n = n, note = note, boundary_warning = at_lower || at_upper)
}

# ── UI ──────────────────────────────────────────────────────────────────────

powercalcUI <- function(id) {
  ns <- NS(id)
  tagList(
    # i18n proof-of-concept (R/helpers/i18n.R): this heading used to be a
    # plain static h4() here, but powercalcUI(id) is called ONCE at app
    # startup to build the shared `ui` object — it has no `rv` and so cannot
    # know which language a given session has selected. Moved into a
    # uiOutput()/renderUI() pair (below, in powercalcServer) so it can read
    # rv$app_language per-session and actually update when the user switches
    # languages. See R/helpers/i18n.R's own header comment for why this is
    # a real structural constraint, not just a stylistic choice.
    uiOutput(ns("pc_title")),
    uiOutput(ns("content"))
  )
}

# ── Server ──────────────────────────────────────────────────────────────────

powercalcServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Best-effort guess at the planned node count from whatever data has
    # already been imported (Step 1) — purely a starting value for the
    # numeric inputs below; the user can always override it, since this tool
    # is explicitly meant to be usable before any data is imported at all.
    guessed_p <- reactive({
      if (!is.null(rv$var_manifest) && length(rv$var_manifest) > 0) {
        length(rv$var_manifest)
      } else if (!is.null(rv$analysis_data) || !is.null(rv$data)) {
        df <- rv$analysis_data %||% rv$data
        sum(sapply(df, is.numeric))
      } else {
        10L
      }
    })

    # Same "best-effort guess from Step 1" reasoning as guessed_p() above,
    # but for sample size (N) — previously missing entirely, so "Sample
    # size (N)" always started blank regardless of imported data.
    # rv$data_processed (not rv$analysis_data) is the right source: N should
    # reflect however many rows are actually available after any Step 1
    # missing-data handling, not the possibly-narrower Step 3 "included
    # variables" analysis matrix (rv$analysis_data doesn't exist until Step
    # 3 has been run at all, and this power check is meant to be usable
    # before that).
    guessed_n <- reactive({
      df <- rv$data_processed %||% rv$data
      if (is.null(df)) NA_integer_ else nrow(df)
    })

    output$pc_preset_note <- renderUI({
      s <- power_calc_preset_settings(input$pc_preset %||% "quick")
      div(class = "text-muted small mt-1", s$label)
    })

    # ── powerly: async run (mirrors the future()/promises pattern used for
    # bootstraps in mod_stability.R, since a powerly() call is exactly the
    # same shape of long-running, CPU-bound task) ───────────────────────────
    pc_running    <- reactiveVal(FALSE)
    pc_start_time <- reactiveVal(NULL)
    pc_timer      <- reactiveTimer(1500)
    pc_result     <- reactiveVal(NULL)
    pc_error      <- reactiveVal(NULL)

    observeEvent(input$pc_run, {
      req(input$pc_nodes, input$pc_range_lower, input$pc_range_upper)
      if (input$pc_range_lower >= input$pc_range_upper) {
        showNotification("The lower end of the search range must be smaller than the upper end.",
                          type = "error")
        return()
      }

      settings    <- power_calc_preset_settings(input$pc_preset %||% "quick")
      nodes       <- input$pc_nodes
      density     <- input$pc_density
      positive    <- input$pc_positive
      measure     <- input$pc_measure
      meas_val    <- input$pc_measure_value
      power_val   <- input$pc_power
      range_lower <- input$pc_range_lower
      range_upper <- input$pc_range_upper
      n_cores     <- rv$n_cores %||% 1L

      pc_running(TRUE)
      pc_start_time(Sys.time())
      pc_error(NULL)
      shinyjs::disable("pc_run")
      showNotification("Sample-size simulation running — this may take several minutes.",
                        id = "pc_run_msg", duration = NULL, type = "message")
    }
    )
  }
  )
}
