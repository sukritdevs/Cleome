#' @include mod_diagnostics.R
NULL

# Power / Sample-Size Guidance — parallel/alternative analysis, not a
# renumbered step (same convention as DAG and Batch Networks). Deliberately
# NOT gated behind rv$network_object: this is a *pre*-analysis tool meant to
# be usable before (or instead of) estimating a network at all, addressing
# a common reviewer question ("was your sample size adequate?").
#
# Two independent tiers of guidance are offered:
#   1. An always-available N:p ratio heuristic (Epskamp et al., 2018; Fried &
#      Cramer, 2017), reusing the same sample_size_badge() helper already
#      used elsewhere in the app (R/helpers/info_panels.R) so the two places
#      in the app that give sample-size guidance never drift apart.
#   2. An optional, more rigorous simulation-based estimate via the CRAN
#      package 'powerly' (Constantin, Schuurman, & Vermunt, 2021), following
#      this project's established optional-package pattern: requireNamespace()
#      guard, greyed-out UI + install instructions when unavailable.

# ── Pure helper functions (top-level, no Shiny/'powerly' dependency — testable
# without either package being installed) ─────────────────────────────────────

#' Suggest a starting sample-size search range for powerly() from the number
#' of nodes planned for the network. There is no single "correct" range —
#' this only picks a reasonable starting window so a first-time user isn't
#' faced with a blank range_lower/range_upper. Grounded in the same N:p
#' heuristic already used by sample_size_badge(): N:p = 3 is the "critical"
#' floor and N:p = 20 is "excellent", so the search window spans roughly
#' that space, clamped to sane absolute bounds.
power_calc_default_range <- function(p) {
  if (is.null(p) || is.na(p) || p < 2) return(c(lower = 100L, upper = 500L))
  p <- as.integer(round(p))
  lower <- max(50L,  as.integer(round(3  * p)))
  upper <- max(lower + 100L, as.integer(round(20 * p)))
  c(lower = lower, upper = upper)
}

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

    # i18n proof-of-concept: t_() reads rv$app_language at call time (see
    # translator() in R/helpers/i18n.R), so re-creating it at the top of
    # every renderUI() below is what makes the title/buttons/intro sentence
    # actually update when the user switches languages, rather than being
    # frozen at whatever language was active on first render.
    output$pc_title <- renderUI({
      t_ <- translator(rv)
      page_header("powercalc", title = t_("powercalc_title"))
    })

    output$content <- renderUI({
      p_guess <- guessed_p()
      n_guess <- guessed_n()
      has_powerly <- requireNamespace("powerly", quietly = TRUE)
      t_ <- translator(rv)

      tagList(
        div(
          class = "cl-lead",
          tags$p(t_("powercalc_plain_intro")),
          tags$p(
            "There are two levels of guidance below. The ", tags$b("quick check"),
            " is a rule of thumb based on the ratio of participants (N) to variables (p). The ",
            tags$b("simulation"), " (needs the optional ", tags$code("powerly"),
            " package) estimates the sample size needed to recover the true edges of a network like the one you plan to estimate."
          ),
          div(class = "cl-guide-note cl-guide-note-warn",
              bsicons::bs_icon("exclamation-triangle"),
              tags$div("A large enough sample does not guarantee a correctly specified model \u2014 it only means edge estimates will be reasonably precise. ",
                       "Always pair this with the bootstrap analysis on the Stability page once you have estimated your actual network."))
        ),

        card(
          class = "mt-3",
          card_header("Quick check: N:p ratio"),
          card_body(
            layout_columns(
              col_widths = c(4, 4, 4),
              numericInput(ns("np_n"), "Sample size (N):", value = n_guess, min = 1, step = 1),
              numericInput(ns("np_p"), "Number of variables (p):", value = p_guess, min = 2, step = 1),
              div(style = "padding-top:1.9rem;", uiOutput(ns("np_badge")))
            ),
            tags$p(class = "text-muted small",
                   "Auto-filled from your imported data (Import) when available \u2014 edit freely."),
            tags$dl(
              class = "cl-kv",
              tags$dt("N:p below 3"),  tags$dd("Critical \u2014 estimates are unreliable."),
              tags$dt("N:p 3 to 5"),   tags$dd("Low \u2014 regularisation is essential; interpret very cautiously."),
              tags$dt("N:p 5 to 10"),  tags$dd("Borderline \u2014 a stability analysis is essential before publication."),
              tags$dt("N:p 10 to 20"), tags$dd("Adequate \u2014 standard analysis is appropriate; stability analysis recommended."),
              tags$dt("N:p 20 or more"), tags$dd("Excellent \u2014 well powered for network estimation.")
            ),
            tags$p(class = "cl-sources",
                   "These bands are rules of thumb following Epskamp, Borsboom, & Fried (2018) and Fried & Cramer (2017); ",
                   "they are not a substitute for the simulation below.")
          )
        ),

        card(
          class = "mt-3",
          card_header("Rigorous check: simulation-based sample size (powerly)"),
          card_body(
            if (!has_powerly) {
              div(
                class = "alert alert-warning",
                bsicons::bs_icon("exclamation-triangle"),
                " This section requires the ", tags$code("powerly"), " package, which is not ",
                "installed. Install it with ", tags$code('install.packages("powerly")'),
                " and reopen this tab to enable it. The quick N:p check above works without it."
              )
            } else {
              tagList(
                layout_sidebar(
                  sidebar = sidebar(
                    width = 300,
                    numericInput(ns("pc_nodes"), "Number of nodes:", value = p_guess, min = 2, step = 1),
                    sliderInput(ns("pc_density"), "Expected network density:", 0.05, 0.9, 0.4, 0.05),
                    sliderInput(ns("pc_positive"), "Proportion of positive edges:", 0, 1, 0.9, 0.05),
                    selectInput(ns("pc_measure"), "Performance measure:",
                                choices = c("Sensitivity (recommended)" = "sen",
                                            "Specificity"               = "spe",
                                            "Matthews correlation"      = "mcc",
                                            "Pearson correlation"       = "rho"),
                                selected = "sen"),
                    sliderInput(ns("pc_measure_value"), "Target value for that measure:", 0, 1, 0.6, 0.05),
                    sliderInput(ns("pc_power"), "Desired power (probability of hitting the target):",
                                0.5, 0.99, 0.8, 0.01),
                    tags$hr(),
                    numericInput(ns("pc_range_lower"), "Search range — lower N:", value = NA, min = 10, step = 10),
                    numericInput(ns("pc_range_upper"), "Search range — upper N:", value = NA, min = 20, step = 10),
                    actionButton(ns("pc_suggest_range"), t_("powercalc_suggest_range"),
                                 class = "btn-outline-secondary btn-sm w-100 mb-2"),
                    selectInput(ns("pc_preset"), "Simulation thoroughness:",
                                choices = c("Quick"    = "quick",
                                            "Standard" = "standard",
                                            "Thorough" = "thorough"),
                                selected = "quick"),
                    uiOutput(ns("pc_preset_note")),
                    actionButton(ns("pc_run"), t_("powercalc_run_analysis"),
                                 class = "btn-primary w-100 mt-2", icon = icon("play"))
                  ),
                  div(
                    uiOutput(ns("pc_progress_ui")),
                    uiOutput(ns("pc_result_ui")),
                    tags$h6(class = "mt-1", "How the simulation works"),
                    tags$ol(
                      class = "small",
                      tags$li("Networks with your chosen number of nodes, density and share of positive edges are simulated at a grid of candidate sample sizes, and a performance measure is recorded for each."),
                      tags$li("A monotone curve is fitted through the simulated points, giving the expected performance at every sample size in your search range."),
                      tags$li("A stratified bootstrap quantifies the uncertainty around the recommended sample size. The search repeats on a narrower range until it converges or reaches the maximum number of iterations.")
                    ),
                    tags$h6("Performance measures"),
                    tags$dl(
                      class = "cl-kv",
                      tags$dt("Sensitivity"), tags$dd("Proportion of true edges the estimated network recovers (true positives). Recommended target."),
                      tags$dt("Specificity"), tags$dd("Proportion of truly absent edges correctly left out (true negatives). Usually high for regularised networks."),
                      tags$dt("Matthews correlation"), tags$dd("Single score combining sensitivity and specificity; useful when edges are sparse."),
                      tags$dt("Pearson correlation"), tags$dd("Correlation between true and estimated edge weights: how faithfully the strength of edges is reproduced.")
                    ),
                    tags$p(class = "cl-sources",
                           "Method: Constantin, Schuurman, & Vermunt (2021). Sparsity of regularised psychological networks: Epskamp & Fried (2018). ",
                           "Use the (i) icons next to each control for the source behind that setting.")
                  )
                )
              )
            }
          )
        )
      )
    })

    # ── Quick N:p badge ─────────────────────────────────────────────────────
    output$np_badge <- renderUI({
      n <- input$np_n; p <- input$np_p
      if (is.null(n) || is.na(n) || is.null(p) || is.na(p) || p <= 0) {
        return(div(class = "text-muted small", "Enter N and p above."))
      }
      b <- sample_size_badge(n, p)
      div(class = paste0("alert alert-", b$class, " py-2 mb-0"),
          bsicons::bs_icon(b$icon), " ", b$label)
    })

    # ── powerly: range suggestion button ─────────────────────────────────────
    observeEvent(input$pc_suggest_range, {
      req(input$pc_nodes)
      rng <- power_calc_default_range(input$pc_nodes)
      updateNumericInput(session, "pc_range_lower", value = rng[["lower"]])
      updateNumericInput(session, "pc_range_upper", value = rng[["upper"]])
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

    output$pc_progress_ui <- renderUI({
      pc_timer()
      if (!pc_running()) return(NULL)
      t_start <- pc_start_time()
      if (is.null(t_start)) return(NULL)
      elapsed <- round(as.numeric(difftime(Sys.time(), t_start, units = "secs")))
      div(
        class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
        tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
        div(
          tags$b("Sample-size simulation running"),
          tags$span(class = "ms-2 text-muted small", sprintf("%ds elapsed", elapsed)),
          div(class = "progress mt-1", style = "height:3px;",
              div(class = "progress-bar progress-bar-striped progress-bar-animated bg-info",
                  role = "progressbar", style = "width:100%;"))
        )
      )
    })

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

      future({
        # Argument set deliberately mirrors the package's own documented
        # working example (?powerly) as closely as possible — nodes/density/
        # positive are passed through to generate the GGM true model and
        # `range`/`constant` (extra genGGM() tuning args mentioned in the
        # model-generation docs) are left at their package-internal defaults
        # rather than guessed at here, since this code path cannot be
        # executed against the real 'powerly' package in this project's
        # development sandbox to confirm hardcoded values would be sane.
        powerly::powerly(
          range_lower     = range_lower,
          range_upper     = range_upper,
          samples         = settings$samples,
          replications    = settings$replications,
          boots           = settings$boots,
          iterations      = settings$iterations,
          model           = "ggm",
          nodes           = nodes,
          density         = density,
          positive        = positive,
          measure         = measure,
          statistic       = "power",
          measure_value   = meas_val,
          statistic_value = power_val,
          cores           = n_cores,
          verbose         = FALSE
        )
      }, seed = TRUE) %...>% (function(method_obj) {
        removeNotification("pc_run_msg")
        pc_result(list(
          recommendation = method_obj$recommendation,
          converged      = method_obj$converged,
          duration       = method_obj$duration,
          range_lower    = range_lower,
          range_upper    = range_upper
        ))
        log_decision(
          rv, step = "Power Analysis", decision = "Sample-size recommendation",
          choice = sprintf(
            "Simulation-based sample size analysis (Constantin, Schuurman, & Vermunt, 2021) for a %d-node GGM (density = %.2f), targeting %s = %.2f with %.0f%% power.",
            nodes, density, toupper(measure), meas_val, power_val * 100
          ),
          rationale = "Pre-analysis power/sample-size check per reviewer best practice.",
          citation_keys = c("constantin_powerly")
        )
        pc_running(FALSE)
        pc_start_time(NULL)
        shinyjs::enable("pc_run")
        showNotification("Sample-size simulation complete.", type = "message")
      }) %...!% (function(e) {
        removeNotification("pc_run_msg")
        pc_running(FALSE)
        pc_start_time(NULL)
        shinyjs::enable("pc_run")
        pc_error(conditionMessage(e))
        showNotification(paste("Sample-size simulation error:", conditionMessage(e)),
                          type = "error", duration = NULL)
      })
    })

    output$pc_result_ui <- renderUI({
      err <- pc_error()
      if (!is.null(err)) {
        return(div(class = "alert alert-danger mt-2", tags$b("Error: "), err))
      }
      res <- pc_result()
      if (is.null(res)) return(NULL)

      interp <- power_calc_interpret_recommendation(res$recommendation, res$range_lower, res$range_upper)

      tagList(
        div(
          class = paste0("alert mt-2 ", if (interp$boundary_warning) "alert-warning" else "alert-success"),
          bsicons::bs_icon(if (interp$boundary_warning) "exclamation-triangle-fill" else "check-circle-fill"),
          " ", tags$b(interp$note)
        ),
        if (!isTRUE(res$converged)) {
          div(class = "alert alert-warning py-2",
              bsicons::bs_icon("info-circle"),
              " The algorithm did not fully converge within the allotted iterations. Treat this",
              " recommendation as approximate, or re-run with the 'Thorough' preset.")
        },
        tags$p(class = "text-muted small",
               sprintf("Simulation runtime: %.1f seconds.", res$duration %||% NA_real_))
      )
    })
  })
}
