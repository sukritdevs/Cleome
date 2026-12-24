#' @include mod_relimp.R
NULL

# Two self-contained pages under "More models" (same convention as DAG, Moderated Networks and
# Relative importance): networks over time, and testing a network's structure on new data.
# The statistics are in R/helpers_temporal.R.

# ── Drawing ─────────────────────────────────────────────────────────────────

# One network with qgraph: circle layout so the three networks over time line up node for node.
draw_tn_network <- function(m, title, directed = FALSE, labels = colnames(m)) {
  if (is.null(m)) { graphics::plot.new(); graphics::text(.5, .5, "Not estimated", col = "#6B7280"); return(invisible()) }
  mx <- max(abs(m[row(m) != col(m)]), .01)
  qgraph::qgraph(m, layout = "circle", directed = directed, labels = labels, theme = "colorblind",
                 maximum = mx, cut = 0, edge.labels = FALSE, vsize = 14, label.scale = FALSE, label.cex = 1, asize = 4,
                 diag = directed, title = title, title.cex = 1.5, mar = c(5, 5, 7, 5))
}

draw_tn_three <- function(res) {
  graphics::layout(matrix(1:3, 1))
  on.exit(graphics::layout(1))
  draw_tn_network(res$temporal, "Temporal (lag 1, within persons)", directed = TRUE)
  draw_tn_network(res$contemporaneous, "Contemporaneous (within persons)")
  draw_tn_network(res$between, "Between persons")
}

.tn_edge_table <- function(m, directed) {
  e <- tn_top_edges(m, directed = directed, k = 1000)
  if (!nrow(e)) return(data.frame(Edge = character(0), Weight = character(0)))
  data.frame(Edge = sprintf("%s %s %s", e$From, if (directed) "\u2192" else "\u2014", e$To),
             Weight = sub("^-", "\u2212", sub("^(-?)0\\.", "\\1.", formatC(e$Weight, format = "f", digits = 3))),
             check.names = FALSE)
}

# ── Networks over time ──────────────────────────────────────────────────────

temporalUI <- function(id) {
  ns <- NS(id)
  tagList(page_header("temporal"), uiOutput(ns("gate_msg")), uiOutput(ns("content")))
}

temporalServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$gate_msg <- renderUI({
      if (is.null(rv$data)) div(class = "alert alert-info", icon("info-circle"), " Import data in Import first.")
    })

    output$content <- renderUI({
      req(rv$data)
      df <- rv$data
      long <- tn_guess_long(df)
      waves <- tn_wave_series(names(df))
      num <- names(df)[vapply(df, is.numeric, logical(1))]
      shape <- if (length(waves) >= 2 && is.null(long)) "panel" else "diary"
      tagList(
        info_panel(
          id = "temporal", title = "About networks over time",
          plain = tagList(
            tags$p("A cross-sectional network shows how variables go together across people at one moment. ",
                   "With repeated measurements the question can be split in three: does a variable predict the others at the next measurement (temporal network), ",
                   "do they go together at the same measurement within a person (contemporaneous network), and do people who are high on one tend to be high on another on average (between-persons network)?"),
            tags$p("Diary or experience-sampling data (many measurements per person, one row each) use a multilevel vector autoregression (mlVAR). ",
                   "Panel data (a few waves, one row per person, a column per wave) use the panel graphical VAR, which separates stable differences between people from change within them.")),
          technical = tagList(
            tags$p("mlVAR estimates the lag-1 regressions with lme4 (two-step: person means as predictors of the between-persons network). ",
                   "The temporal network is directed and its edges are unstandardised regression weights; the contemporaneous and between-persons networks are partial correlations. ",
                   "Edges with p \u2265 \u03b1 are hidden."),
            tags$p("The panel GVAR (psychonetrics::panelgvar, FIML) adds a random intercept per variable; edges are pruned at \u03b1 = .01 and the model refitted. ",
                   "Its temporal edges are partial directed correlations.")),
          warning = "Temporal edges are lagged prediction within persons, not causal effects. With few waves (panel data) or short series (fewer than about 30 measurements per person) the estimates are unstable.",
          ref_keys = c("epskamp_ggm_2018", "epskamp_panelgvar", "hamaker_clpm")),
        layout_sidebar(
          sidebar = sidebar(width = 300,
            radioButtons(ns("tn_shape"), "Your data", c("Diary / experience sampling (long)" = "diary", "Panel (wide, 3 or more waves)" = "panel"), shape),
            conditionalPanel(sprintf("input['%s'] == 'diary'", ns("tn_shape")),
              selectizeInput(ns("tn_vars"), "Variables in the network", num, multiple = TRUE,
                             selected = setdiff(intersect(colnames(rv$analysis_data) %||% num, num), c(long$id, long$beep))),
              selectInput(ns("tn_id"), "Person id", names(df), long$id %||% names(df)[1]),
              selectInput(ns("tn_beep"), "Measurement order (beep)", c("(row order)" = "", num), long$beep %||% ""),
              selectInput(ns("tn_day"), "Day (optional; no lag across nights)", c("(none)" = "", names(df)), ""),
              selectInput(ns("tn_temporal"), "Temporal effects", stats::setNames(names(TN_RANDOM), TN_RANDOM), "orthogonal"),
              selectInput(ns("tn_contemp"), "Contemporaneous effects", stats::setNames(names(TN_RANDOM), TN_RANDOM), "orthogonal"),
              radioButtons(ns("tn_rule"), "Undirected edges kept when", c("Either node's test is significant (or)" = "or",
                           "Both nodes' tests are significant (and)" = "and"), "or"),
              checkboxInput(ns("tn_fdr"), "Control the false discovery rate of temporal edges (5%)", FALSE),
              checkboxInput(ns("tn_detrend"), "Remove each person's linear trend first", FALSE)),
            conditionalPanel(sprintf("input['%s'] == 'panel'", ns("tn_shape")),
              if (length(waves)) checkboxGroupInput(ns("tn_series"), "Repeated variables",
                stats::setNames(names(waves), sprintf("%s (%d waves)", names(waves), lengths(waves))), names(waves))
              else p(class = "small text-muted", "No columns named like sleep_t1, sleep_t2, sleep_t3 were found."),
              checkboxInput(ns("tn_wave_detrend"), "Remove change in the average across waves first", FALSE)),
            actionButton(ns("tn_run"), "Estimate networks", class = "btn-primary w-100", icon = icon("play"))),
          div(uiOutput(ns("tn_summary")), plotOutput(ns("tn_plot"), height = "430px"),
              uiOutput(ns("tn_dl_ui")), uiOutput(ns("tn_tables")))
        )
      )
    })

    observeEvent(input$tn_run, {
      df <- rv$data; req(df)
      res <- tryCatch(withProgress(message = "Estimating networks over time", value = .3, {
        if (identical(input$tn_shape, "panel")) {
          waves <- tn_wave_series(names(df))[input$tn_series %||% character(0)]
          if (length(waves) < 2) stop("Choose at least two repeated variables.")
          fit_panel_networks(df, waves, detrend = isTRUE(input$tn_wave_detrend))
        } else {
          vars <- input$tn_vars %||% character(0)
          if (length(vars) < 2) stop("Choose at least two variables.")
          fit_mlvar_networks(df, vars, input$tn_id, input$tn_beep, input$tn_day, input$tn_temporal, input$tn_contemp,
                             rule = input$tn_rule %||% "or", detrend = isTRUE(input$tn_detrend), fdr = isTRUE(input$tn_fdr))
        }
      }), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
      req(res)
      rv$temporal_result <- res
      if (res$method == "mlvar") {
        record_analysis(rv, "temporal", res[c("method", "vars", "id", "beep", "day", "temporal_type", "contemporaneous_type", "alpha", "rule", "detrend", "fdr")])
        log_decision(rv, "Networks over time", "Model",
          sprintf("mlVAR (lag 1; temporal effects %s, contemporaneous effects %s); %d persons, median %s measurements",
                  tolower(TN_RANDOM[[res$temporal_type]]), tolower(TN_RANDOM[[res$contemporaneous_type]]), res$n_persons, res$t_median),
          rationale = "Repeated measurements within persons: temporal, contemporaneous and between-persons networks.",
          citation_keys = "epskamp_ggm_2018")
      } else {
        record_analysis(rv, "temporal", list(method = "panelgvar", series = res$series, prune_alpha = res$prune_alpha, stepup = res$stepup, detrend = res$detrend))
        log_decision(rv, "Networks over time", "Model",
          sprintf("Panel GVAR (psychonetrics, FIML, pruned at alpha = %s); %d variables over %d waves", res$prune_alpha, length(res$vars), res$waves),
          rationale = "Panel data: random intercepts separate stable differences between people from within-person change.",
          citation_keys = "epskamp_panelgvar")
      }
    })

    output$tn_summary <- renderUI({
      r <- rv$temporal_result; req(r)
      txt <- if (r$method == "mlvar")
        sprintf("mlVAR on %d persons, %s measurements (median %s per person, fewest %s). Edges with p < %s shown.",
                r$n_persons, format(r$n_obs, big.mark = ","), r$t_median, r$t_min, sub("^0", "", r$alpha))
      else sprintf("Panel GVAR on %d people over %d waves. Final model: CFI = %s, RMSEA = %s, BIC = %.1f; saturated model: CFI = %s, RMSEA = %s, BIC = %.1f.",
                   r$n_persons, r$waves, .tn_num0(r$fit[["cfi"]]), .tn_num0(r$fit[["rmsea"]]), r$fit[["bic"]],
                   .tn_num0(r$fit_saturated[["cfi"]]), .tn_num0(r$fit_saturated[["rmsea"]]), r$fit_saturated[["bic"]]) |>
             paste("CFI is computed against psychonetrics' baseline with stationary random intercepts, which is stricter than the independence baseline of older reports, so it comes out lower: on Epskamp's (2020) panel example it gives .95 where the paper reported .97.",
                   overfit_note(r$fit[["chisq"]], r$fit[["df"]], r$fit[["tli"]], r$fit[["npar"]], r$fit[["nobs"]]))
      counts <- sprintf("%d temporal, %d contemporaneous and %s between-persons edges.",
                        tn_edge_count(r$temporal, TRUE), tn_edge_count(r$contemporaneous),
                        if (is.null(r$between)) "no" else tn_edge_count(r$between))
      tagList(
        div(class = "alert alert-light border small", txt, " ", counts),
        if (r$method == "mlvar" && r$t_median < 30) div(class = "alert alert-warning small",
          "Fewer than 30 measurements per person on average: the temporal network is likely to be unstable."),
        if (r$method == "mlvar" && ((r$temporal_type == "correlated" || r$contemporaneous_type == "correlated") && length(r$vars) > 8 ||
                                    length(r$vars) > 20)) div(class = "alert alert-warning small",
          "The two-step estimator handles about 8 variables with correlated random effects and about 20 with uncorrelated ones (Epskamp et al., 2018); with more, consider fewer variables or uncorrelated random effects."),
        if (r$method == "mlvar" && length(r$trends) && any(r$trends > .2, na.rm = TRUE)) div(class = "alert alert-warning small",
          sprintf("Many people show a trend over time in %s (%s of persons with p < .05; about 5%% expected by chance). The model assumes each person's process is stable; consider removing each person's trend.",
                  paste(names(r$trends)[r$trends > .2], collapse = ", "), paste(sprintf("%.0f%%", 100 * r$trends[r$trends > .2]), collapse = ", "))),
        if (r$method == "panelgvar" && r$n_persons < 500) div(class = "alert alert-warning small",
          "Fewer than 500 people: the simulations behind this method started at 500, and estimation often failed or missed edges at the smaller sizes (Epskamp, 2020). Treat the networks as tentative."),
        if (is.null(r$between)) div(class = "alert alert-warning small",
          "The between-persons network could not be estimated: the person means barely differ, or there are too few persons."))
    })
    output$tn_dl_ui <- renderUI({ req(rv$temporal_result); figure_download_ui(ns, "dl_tn") })
    output$tn_plot <- renderPlot({ r <- rv$temporal_result; req(r); draw_tn_three(r) }, res = 96)
    register_figure_downloads(output, "dl_tn", rv, function(ext) paste0("networks_over_time.", ext),
                              function() draw_tn_three(rv$temporal_result), width = 13, height = 5)

    output$tn_tables <- renderUI({
      r <- rv$temporal_result; req(r)
      tagList(
        layout_columns(col_widths = c(4, 4, 4),
          card(fill = FALSE, card_header("Temporal edges (from \u2192 to)"), tableOutput(ns("tn_t_dt"))),
          card(fill = FALSE, card_header("Contemporaneous edges"), tableOutput(ns("tn_c_dt"))),
          card(fill = FALSE, card_header("Between-persons edges"), tableOutput(ns("tn_b_dt")))),
        interpret_note(
          interpret = c("An arrow from A to B in the temporal network means that when a person is higher than usual on A, they tend to be higher (or lower, for a negative edge) than usual on B at the next measurement, holding the other variables constant.",
                        "Contemporaneous edges are associations within the same measurement window; they may reflect effects faster than the time between measurements.",
                        "Between-persons edges describe people's averages and say nothing about processes within a person."),
          report = "The temporal network contained [k] edges; the strongest was from A to B (b = .xx). The contemporaneous network ...",
          ref_keys = c("epskamp_ggm_2018")))
    })
    edge_tab <- function(m, directed) {
      if (is.null(m)) return(data.frame(Note = "Not estimated"))
      t <- .tn_edge_table(m, directed)
      if (!nrow(t)) data.frame(Note = "No edges") else t
    }
    output$tn_t_dt <- renderTable({ r <- rv$temporal_result; req(r); edge_tab(r$temporal, TRUE) }, spacing = "s")
    output$tn_c_dt <- renderTable({ r <- rv$temporal_result; req(r); edge_tab(r$contemporaneous, FALSE) }, spacing = "s")
    output$tn_b_dt <- renderTable({ r <- rv$temporal_result; req(r); edge_tab(r$between, FALSE) }, spacing = "s")
  })
}

# ── Confirm a network on new data ───────────────────────────────────────────

confirmUI <- function(id) {
  ns <- NS(id)
  tagList(page_header("confirm"), uiOutput(ns("gate_msg")), uiOutput(ns("content")))
}

confirmServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$gate_msg <- renderUI({
      if (is.null(rv$data)) div(class = "alert alert-info", icon("info-circle"), " Import data in Import first.")
    })

    output$content <- renderUI({
      req(rv$data)
      tagList(
        info_panel(
          id = "confirm", title = "About confirmatory network testing",
          plain = tagList(
            tags$p("A network estimated from one sample has a particular set of edges. Confirmatory testing asks whether that structure, ",
                   "with the same edges present and the same edges absent, also describes new data. The edge weights are re-estimated; only which edges exist is fixed."),
            tags$p("Use a second, independent dataset, or split your data in two: estimate the network on one half and test it on the other.")),
          technical = tagList(tags$p(
            "The structure is fitted as a Gaussian graphical model (psychonetrics::ggm, maximum likelihood, FIML when data are missing) with the absent edges fixed to 0. ",
            "Fit is judged with \u03c7\u00b2, CFI, TLI, RMSEA and SRMR, as for a confirmatory factor model. ",
            "Fit is judged as Kan et al. (2020) did: good when RMSEA \u2264 .05 and CFI > .97, acceptable when RMSEA \u2264 .08 and CFI \u2265 .95. These cut-offs come from factor models and are rough guides here.")),
          warning = "Testing the structure on the same data it was estimated from says little: the fit will look good by construction.",
          ref_keys = c("kan_2020", "epskamp_ggm_2018")),
        layout_sidebar(
          sidebar = sidebar(width = 300,
            radioButtons(ns("cf_source"), "Test the structure on",
              c("The other half of my data (split now)" = "split", "A second dataset" = "upload"), "split"),
            conditionalPanel(sprintf("input['%s'] == 'upload'", ns("cf_source")),
              p(class = "small text-muted", "Uses the network from Estimate. The file needs the same variable names."),
              fileInput(ns("cf_file"), "Confirmatory data (CSV)", accept = ".csv")),
            conditionalPanel(sprintf("input['%s'] == 'split'", ns("cf_source")),
              p(class = "small text-muted", "A random half (seed 2026) is used to find the structure, the other half to test it."),
              radioButtons(ns("cf_explore"), "Structure found with", c("EBICglasso, with the settings from Estimate" = "ebicglasso",
                           "Partial correlations pruned at \u03b1 = .01, then step-up search (Kan et al., 2020)" = "pruned"), "ebicglasso")),
            actionButton(ns("cf_run"), "Test the structure", class = "btn-primary w-100", icon = icon("play"))),
          div(uiOutput(ns("cf_result")))
        )
      )
    })

    observeEvent(input$cf_run, {
      res <- tryCatch(withProgress(message = "Testing the network structure", value = .3, {
        if (identical(input$cf_source, "upload")) {
          if (is.null(rv$weight_matrix)) stop("Estimate a network in Estimate first.")
          if (is.null(input$cf_file)) stop("Choose the confirmatory data file.")
          d2 <- utils::read.csv(input$cf_file$datapath, check.names = FALSE)
          adj <- rv$weight_matrix; vars <- colnames(adj)
          out <- confirm_network(adj, d2)
          c(out, list(source = "upload", file = input$cf_file$name, n_explore = nrow(rv$analysis_data %||% rv$data)))
        } else {
          df <- rv$analysis_data %||% rv$data
          df <- df[, vapply(df, is.numeric, logical(1)), drop = FALSE]
          if (ncol(df) < 3) stop("The network needs at least three numeric variables.")
          sp <- tn_split_half(nrow(df))
          p <- rv$estimation_params %||% list()
          gamma <- suppressWarnings(as.numeric(p$gamma %||% NA)); if (is.na(gamma)) gamma <- .5
          cor_method <- if (identical(p$cor_type, "spearman")) "spearman" else "cor_auto"
          explore <- input$cf_explore %||% "ebicglasso"
          adj <- tn_explore_structure(df[sp$explore, ], explore, gamma, cor_method)
          out <- confirm_network(adj, df[sp$confirm, ])
          c(out, list(source = "split", explore = explore, n_explore = length(sp$explore), gamma = gamma, cor_method = cor_method, vars = names(df)))
        }
      }), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
      req(res)
      res$verdict <- tn_confirm_verdict(res)
      rv$confirm_result <- res
      record_analysis(rv, "confirm", res[intersect(c("source", "explore", "estimator", "n", "n_explore", "edges", "possible", "gamma", "cor_method", "vars", "file"), names(res))])
      log_decision(rv, "Confirmatory testing", "Data for the test",
        if (res$source == "split") sprintf("Random split (seed 2026): EBICglasso on %d rows, structure tested on the other %d", res$n_explore, res$n)
        else sprintf("Network from Estimate tested on a second dataset (%s, N = %d)", res$file, res$n),
        rationale = "Whether the network's structure holds in data it was not estimated from.",
        citation_keys = "kan_2020")
    })

    output$cf_result <- renderUI({
      r <- rv$confirm_result; req(r)
      cls <- switch(r$verdict, good = "alert-success", acceptable = "alert-light border", poor = "alert-warning")
      head <- switch(r$verdict, good = "The structure fits the confirmatory data well",
                     acceptable = "The structure fits the confirmatory data acceptably",
                     poor = "The structure does not fit the confirmatory data well")
      tagList(
        div(class = paste("alert", cls),
            tags$b(head), tags$br(), tn_fit_text(r), tags$br(),
            tags$span(class = "small", sprintf("%d of %d possible edges; N = %d in the confirmatory %s.",
                      r$edges, r$possible, r$n, if (r$source == "split") "half" else "dataset")), tags$br(),
            tags$span(class = "small", overfit_note(r$chisq, r$df, r$tli, r$npar %||% NA, r$n))),
        interpret_note(
          interpret = c("Good fit means the pattern of present and absent edges also describes the new data; it does not mean the edge weights are the same.",
                        "Poor fit means some edges absent from the network are needed in the new data (or the samples differ). Comparing the two networks directly (Compare Groups) shows where."),
          report = paste0(if (r$source == "split") "The network structure estimated in the exploratory half was fitted to the confirmatory half"
                          else "The structure of the estimated network was fitted to the independent sample",
                          " as a Gaussian graphical model with absent edges fixed to zero: ", tn_fit_text(r), "."),
          ref_keys = c("kan_2020", "preacher_parsimony", "maccallum_1992")))
    })
  })
}
