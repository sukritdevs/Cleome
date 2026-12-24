#' @include mod_comparison.R helpers_psychometrics_output.R helpers_group_matrix.R
NULL

# Module — EGA pipeline (Psychometrics)
#
# A staged workflow from Anyan, Strand, Hjemdal & Nordahl (2026) that triangulates
# latent-variable and network methods on one scale:
#   split -> EFA -> EGA (+ bootstrap, sensitivity) -> final structure -> CFA (WLSMV)
#         -> validity -> measurement invariance -> group differences -> write-up
# The computation lives in R/helpers_psychometrics*.R; this file is the interface.

# EFA / EGA / CFA shares. A share of 0 skips that stage (EGA cannot be skipped).
PSY_SPLITS <- c("30 / 30 / 40 (default)" = "30,30,40", "25 / 25 / 50" = "25,25,50", "33 / 33 / 34" = "33,33,34", "40 / 30 / 30" = "40,30,30",
                "No EFA: 0 / 50 / 50" = "0,50,50", "No CFA (explore only): 50 / 50 / 0" = "50,50,0",
                "EGA only: 0 / 100 / 0" = "0,100,0", "Custom…" = "custom")

psychometricsUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("psychometrics"),
    uiOutput(ns("gate_msg")),
    uiOutput(ns("psy_main"))
  )
}

psychometricsServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"), " Import a dataset first. The EGA pipeline uses the raw item responses.")
      else if (!all(vapply(c("psych", "lavaan", "semTools"), requireNamespace, logical(1), quietly = TRUE)))
        div(class = "alert alert-warning", bsicons::bs_icon("exclamation-triangle"),
            " This page needs the packages psych, lavaan and semTools. Run ",
            tags$code('install.packages(c("psych", "lavaan", "semTools"))'), " and restart Cleome.")
    })

    num_cols <- reactive({
      req(rv$data)
      names(rv$data)[vapply(rv$data, is.numeric, logical(1))]
    })
    default_items <- reactive({
      inc <- if (!is.null(rv$var_manifest)) names(Filter(function(v) isTRUE(v$include), rv$var_manifest)) else num_cols()
      intersect(inc, num_cols())
    })
    group_cols <- reactive({
      req(rv$data)
      names(rv$data)[vapply(rv$data, function(v) { k <- length(unique(stats::na.omit(v))); k >= 2 && k <= 8 }, logical(1))]
    })

    # ── Setup panel ───────────────────────────────────────────────────────────
    output$psy_main <- renderUI({
      req(rv$data)
      layout_sidebar(
        sidebar = sidebar(
          width = 330,
          selectizeInput(ns("psy_items"), "Questionnaire items:", choices = num_cols(), selected = default_items(), multiple = TRUE),
          selectInput(ns("psy_group"), "Compare groups on (optional):", choices = c("None" = "", group_cols())),
          uiOutput(ns("psy_group_levels_ui")),
          checkboxInput(ns("psy_stratify"), "Keep each group's share equal in the three samples", value = TRUE),
          selectizeInput(ns("psy_criteria"), "Related measures for validity (optional):", choices = num_cols(), selected = NULL, multiple = TRUE),
          tags$hr(),
          selectInput(ns("psy_split"), "Split into EFA / EGA / CFA samples (%):", choices = PSY_SPLITS, selected = isolate(input$psy_split) %||% "30,30,40"),
          conditionalPanel(
            sprintf("input['%s'] == 'custom'", ns("psy_split")),
            div(class = "d-flex gap-2",
                numericInput(ns("psy_split_efa"), "EFA %", value = isolate(input$psy_split_efa) %||% 30, min = 0, max = 100, step = 5),
                numericInput(ns("psy_split_ega"), "EGA %", value = isolate(input$psy_split_ega) %||% 30, min = 0, max = 100, step = 5),
                numericInput(ns("psy_split_cfa"), "CFA %", value = isolate(input$psy_split_cfa) %||% 40, min = 0, max = 100, step = 5))),
          uiOutput(ns("psy_split_info")),
          numericInput(ns("psy_seed"), "Random seed:", value = 2026, min = 1, step = 1),
          radioButtons(ns("psy_boot_type"), "Bootstrap for EGA:", inline = TRUE,
                       choices = c("Parametric" = "parametric", "Resampling" = "resampling"), selected = "parametric"),
          numericInput(ns("psy_boot_iter"), "Bootstrap replicates:", value = 500, min = 100, max = 5000, step = 100),
          checkboxInput(ns("psy_sensitivity"), "Also run the TMFG + Louvain sensitivity check", value = TRUE),
          uiOutput(ns("psy_prespec_ui")),
          actionButton(ns("psy_run"), "Run full workflow", class = "btn-primary w-100", icon = icon("play")),
          div(class = "small text-muted mt-2", "The bootstrap is the slow part: allow a few minutes for 500 replicates.")
        ),
        tagList(
            info_panel(
              "psychometrics",
              plain = c("Checks whether a questionnaire measures what you think it does, using two kinds of evidence side by side: factor analysis (items are caused by hidden factors) and network analysis (items influence each other). When both point to the same structure, you can trust it more.",
                        "The workflow splits your respondents into three groups so that each step uses fresh data: one to explore with factor analysis, one to explore with a network, and one to confirm the result, test validity, and compare groups. You can change the split, or set the factor-analysis or the confirmation share to 0 to skip that step (the network step always runs)."),
              technical = "Exploratory factor analysis (weighted least squares, polychoric correlations, promax) and exploratory graph analysis (EBICglasso + Walktrap, with bootstrap item stability and structural consistency) each propose a structure; items flagged by either are removed; the remaining structure is confirmed with WLSMV CFA in an independent sample, then tested for convergent and incremental validity and measurement invariance (Wu & Estabrook thresholds, loadings, intercepts).",
              warning = "Needs enough people: a few hundred at least, because the sample is divided in three. Items should be responses to the same questionnaire, not a mix of unrelated variables.",
              ref_keys = c("anyan_2026", "golino_ega", "wu_estabrook"), title = "About the EGA pipeline"),
          uiOutput(ns("psy_results"))
        )
      )
    })

    # a related measure cannot also be an item of the scale
    observeEvent(input$psy_items, {
      cur <- isolate(input$psy_criteria)
      updateSelectizeInput(session, "psy_criteria", choices = setdiff(num_cols(), input$psy_items), selected = setdiff(cur, input$psy_items))
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    output$psy_group_levels_ui <- renderUI({
      g <- input$psy_group
      if (is.null(g) || !nzchar(g) || is.null(rv$data[[g]])) return(NULL)
      lv <- sort(unique(as.character(stats::na.omit(rv$data[[g]]))))
      if (length(lv) <= 2) return(div(class = "small text-muted mb-2", paste("Groups:", paste(lv, collapse = " vs "))))
      selectizeInput(ns("psy_group_levels"), "Compare these two groups:", choices = lv, selected = lv[1:2], multiple = TRUE,
                     options = list(maxItems = 2))
    })

    # variable groups defined on the Import page can serve as a pre-specified structure
    prespecified <- reactive({
      its <- input$psy_items
      if (is.null(its) || is.null(rv$var_manifest)) return(NULL)
      g <- vapply(its, function(v) rv$var_manifest[[v]]$group %||% "", "")
      g <- g[nzchar(g)]
      if (length(unique(g)) < 2 || length(g) < length(its)) return(NULL)
      split(names(g), g)
    })
    # An expected structure to test against what EFA and EGA find: either the
    # variable groups from Import, or one typed in here (factor names, then which
    # factor each item belongs to).
    output$psy_prespec_ui <- renderUI({
      has_imp <- !is.null(prespecified())
      choices <- c("None" = "none")
      if (has_imp) choices <- c(choices, stats::setNames("import", sprintf("Use the %d groups defined on Import", length(prespecified()))))
      choices <- c(choices, "Define it here" = "manual")
      prev <- isolate(input$psy_expected_mode)
      sel <- if (!is.null(prev) && prev %in% choices) prev else if (has_imp) "import" else "none"
      tagList(
        radioButtons(ns("psy_expected_mode"), "Expected structure (optional):", choices = choices, selected = sel),
        div(class = "small text-muted mb-2",
            "If you already know which items should form which factor, say so here. It is tested as an extra model and compared with the structure the data suggest."),
        conditionalPanel(
          sprintf("input['%s'] == 'manual'", ns("psy_expected_mode")),
          textInput(ns("psy_exp_names"), "Factor names, comma separated:", placeholder = "e.g. Worry, Low mood"),
          uiOutput(ns("psy_exp_assign")),
          uiOutput(ns("psy_exp_check"))
        )
      )
    })

    exp_factors <- reactive({
      f <- trimws(strsplit(input$psy_exp_names %||% "", ",")[[1]])
      unique(f[nzchar(f)])
    })
    exp_input_id <- function(item) paste0("psy_exp_f_", gsub("[^A-Za-z0-9_]", "_", item))

    output$psy_exp_assign <- renderUI({
      its <- input$psy_items; fs <- exp_factors()
      if (length(its) < 4 || length(fs) < 2)
        return(div(class = "small text-muted mb-2", "Choose your items and type at least two factor names to assign them."))
      ch <- c("not part of the expected model" = "", stats::setNames(fs, fs))
      div(style = "max-height: 280px; overflow-y: auto; padding-right: 4px;",
          lapply(its, function(v) {
            id <- exp_input_id(v)
            cur <- isolate(input[[id]])
            lab <- node_label_for(rv, v)
            selectInput(ns(id), if (identical(lab, v)) v else paste0(v, " — ", lab), choices = ch,
                        selected = if (!is.null(cur) && cur %in% fs) cur else "")
          }))
    })

    # the structure the workflow will compare against: list(structure, problems)
    expected_structure <- reactive({
      mode <- input$psy_expected_mode %||% "none"
      if (identical(mode, "import")) return(list(structure = prespecified(), problems = character()))
      if (!identical(mode, "manual")) return(list(structure = NULL, problems = character()))
      its <- input$psy_items
      asg <- vapply(its, function(v) input[[exp_input_id(v)]] %||% "", "")
      names(asg) <- its
      psy_expected_structure(its, exp_factors(), asg)
    })

    output$psy_exp_check <- renderUI({
      es <- expected_structure()
      if (length(es$problems)) return(div(class = "small text-warning mb-2", paste(es$problems, collapse = " ")))
      if (is.null(es$structure)) return(NULL)
      n_in <- length(unlist(es$structure)); n_all <- length(input$psy_items)
      cfa_off <- isTRUE(split_props()$raw[3] == 0)
      tagList(
        div(class = "small text-success mb-2",
            sprintf("%d factors, %d of %d items assigned.%s", length(es$structure), n_in, n_all,
                    if (n_in < n_all) " Unassigned items are left out of this model only." else "")),
        if (cfa_off) div(class = "small text-warning mb-2", "The CFA sample is set to 0, so this expected structure will not be tested."))
    })

    # ── Split of the respondents ──────────────────────────────────────────────
    # The three shares (EFA, EGA, CFA) from the preset or the custom boxes. A share of 0 skips that stage;
    # EGA cannot be skipped. `props` is NULL when the input cannot be used, `problems` says why.
    split_props <- reactive({
      sel <- input$psy_split %||% "30,30,40"
      v <- if (identical(sel, "custom")) c(input$psy_split_efa, input$psy_split_ega, input$psy_split_cfa) else strsplit(sel, ",")[[1]]
      v <- suppressWarnings(as.numeric(v))
      problems <- character()
      if (length(v) != 3 || anyNA(v)) problems <- "Enter a percentage (0 or more) for each of the three samples."
      else if (any(v < 0)) problems <- "Percentages cannot be negative."
      else if (v[2] <= 0) problems <- "The EGA sample cannot be 0: it is the core of this pipeline. EFA and CFA can be set to 0 to skip them."
      list(raw = v, problems = problems,
           props = if (length(problems)) NULL else stats::setNames(v / sum(v), c("EFA", "EGA", "CFA")))
    })

    output$psy_split_info <- renderUI({
      sp <- split_props()
      if (length(sp$problems)) return(div(class = "small text-danger mb-2", sp$problems))
      its <- input$psy_items
      n <- if (!is.null(rv$data) && length(its) && all(its %in% names(rv$data))) sum(stats::complete.cases(rv$data[its])) else NA_integer_
      pr <- sp$props
      msgs <- list()
      if (!is.na(n)) {
        sz <- round(pr * n)
        msgs <- c(msgs, list(tags$div(sprintf("About %s respondents (of %d with complete answers).",
                                              paste(sprintf("%s %d", names(sz), sz)[pr > 0], collapse = " · "), n))))
        small <- names(pr)[pr > 0 & sz < 3 * length(its) & names(pr) != "CFA"]
        if (length(small)) msgs <- c(msgs, list(tags$div(class = "text-warning",
                                                         sprintf("The %s sample has fewer than 3 people per item; results may be unstable.", paste(small, collapse = " and ")))))
      }
      skipped <- names(pr)[pr == 0]
      if (length(skipped)) msgs <- c(msgs, list(tags$div(class = "text-info",
        sprintf("Skipped: %s. %s", paste(skipped, collapse = " and "),
                paste(c(if ("EFA" %in% skipped) "The structure then comes from the EGA alone.",
                        if ("CFA" %in% skipped) "There is then no confirmatory test, validity, invariance or group comparison."), collapse = " ")))))
      if (!isTRUE(all.equal(sum(sp$raw), 100))) msgs <- c(msgs, list(tags$div("The shares do not add up to 100, so they are rescaled.")))
      div(class = "small text-muted mb-2", msgs)
    })

    # ── Run ───────────────────────────────────────────────────────────────────
    # the data the workflow uses: the grouping variable restricted to the chosen levels
    prep_data <- function(grp) {
      d <- as.data.frame(rv$data)
      if (!is.null(grp) && nzchar(grp) && !is.null(d[[grp]])) {
        lv <- input$psy_group_levels
        if (!is.null(lv) && length(lv) == 2) d <- d[as.character(d[[grp]]) %in% lv, , drop = FALSE]
        d[[grp]] <- droplevels(factor(as.character(d[[grp]])))
      }
      d
    }

    run_workflow <- function() {
      its <- input$psy_items
      validate(need(length(its) >= 4, "Choose at least four items."))
      grp <- input$psy_group; if (!is.null(grp) && !nzchar(grp)) grp <- NULL
      d <- prep_data(grp)
      es <- expected_structure()
      validate(need(!(identical(input$psy_expected_mode, "manual") && is.null(es$structure)),
                    paste("Expected structure:", paste(es$problems, collapse = " "))))
      crit <- input$psy_criteria
      criteria <- if (length(crit)) stats::setNames(crit, vapply(crit, function(v) node_label_for(rv, v), "")) else NULL
      sp <- split_props()
      validate(need(is.null(sp$problems) || !length(sp$problems), paste("Split:", paste(sp$problems, collapse = " "))))
      props <- sp$props
      withProgress(message = "EGA pipeline", value = 0, {
        steps <- c("EFA" = .1, "EGA" = .45, "EGA sensitivity" = .7, "CFA" = .85, "Invariance" = .95)
        res <- psy_run_workflow(
          d, its, group = grp, criteria = criteria,
          strata = if (isTRUE(input$psy_stratify) && !is.null(grp)) grp else NULL, props = props,
          boot_iter = as.integer(input$psy_boot_iter %||% 500), boot_type = input$psy_boot_type %||% "parametric",
          ncores = rv$n_cores %||% 1L, seed = as.integer(input$psy_seed %||% 2026),
          prespecified = es$structure,
          ega_sensitivity = isTRUE(input$psy_sensitivity),
          progress = function(m) setProgress(value = unname(steps[m] %||% .5), message = paste("EGA pipeline:", m)))
      })
      res
    }

    observeEvent(input$psy_run, {
      req(rv$data)
      res <- tryCatch(run_workflow(), error = function(e) { showNotification(paste("EGA pipeline:", conditionMessage(e)), type = "error", duration = NULL); NULL })
      if (is.null(res)) return()
      res$run_id <- stats::runif(1)
      res$prespecified <- expected_structure()$structure   # kept so an edited structure is still compared with it
      store_result(res)
      record_analysis(rv, "psychometrics", list(items = res$items, group = res$group, strata = res$strata, seed = res$seed,
                                               props = as.numeric(res$props),
                                               boot_iter = res$boot_iter, boot_type = res$boot_type, sensitivity = !is.null(res$ega_alt),
                                               criteria = input$psy_criteria))
      log_decision(rv, step = "EGA pipeline", decision = "Structure",
                   choice = sprintf("%d items, %d factors after %s (seed %d)", length(res$structure$keep), length(res$structure$factors),
                                    if (is.null(res$efa)) "EGA" else "EFA + EGA", res$seed),
                   rationale = paste0(
                     if (is.null(res$efa)) "Dimensionality was explored with exploratory graph analysis"
                     else "Dimensionality was triangulated across exploratory factor analysis and exploratory graph analysis in separate samples",
                     if (is.null(res$cfa)) ", with no separate confirmatory sample." else ", then confirmed in an independent sample."),
                   citation_keys = c("anyan_2026", "golino_ega"))
      showNotification("EGA pipeline finished.", type = "message")
    })

    # The tabs re-render only when a new analysis or a new structure arrives (run_id changes), not when the
    # stability check or the incremental-validity test adds to the stored result: otherwise the card would jump
    # back to the Overview tab each time and wipe the user's selections.
    res_key <- reactiveVal(NULL)
    has_res <- reactiveVal(FALSE)      # the tab container itself only needs to know whether a result exists
    observe({
      r <- rv$psy_result
      k <- if (is.null(r)) NULL else (r$run_id %||% r$seed)
      if (!identical(k, isolate(res_key()))) res_key(k)
      h <- !is.null(r)
      if (!identical(h, isolate(has_res()))) has_res(h)
    })

    store_result <- function(res) {
      # keep the label of each variable for the write-up and tables
      rv$psy_result <- res
      rv$export_psy <- tryCatch(psy_tables(res), error = function(e) NULL)
      rv$psy_est_id <- rv$estimation_id %||% 0L
    }

    # ── Re-run the confirmatory stages with an edited structure ───────────────
    observeEvent(input$psy_refit, {
      res <- rv$psy_result; req(res)
      keep <- input$psy_keep
      if (length(keep) < 4) { showNotification("Keep at least four items.", type = "warning"); return() }
      nm <- trimws(strsplit(input$psy_factor_names %||% "", ",")[[1]])
      st <- psy_restructure(res$structure$table, keep, nm[nzchar(nm)])
      if (length(st$factors) == 0) return()
      if (is.null(res$s3)) {   # no confirmatory sample: only the structure itself changes
        res$structure <- st; res$run_id <- stats::runif(1)
        store_result(res)
        showNotification("Structure updated. There is no confirmatory sample, so nothing was re-tested.", type = "message")
        return()
      }
      out <- tryCatch(withProgress(message = "Re-running confirmatory stages", value = .5,
                                   psy_confirm(res$s3, st, group = res$group, criteria = res$criteria_map, prespecified = res$prespecified)),
                      error = function(e) { showNotification(paste("CFA:", conditionMessage(e)), type = "error", duration = NULL); NULL })
      if (is.null(out)) return()
      res$structure <- st; for (nmx in names(out)) res[[nmx]] <- out[[nmx]]
      res$run_id <- stats::runif(1)
      res$incremental <- NULL
      store_result(res)
      showNotification("Confirmatory stages re-run with the edited structure.", type = "message")
    })

    # ── Results ───────────────────────────────────────────────────────────────
    output$psy_results <- renderUI({
      if (!has_res()) {
        return(div(class = "text-muted p-4",
                   bsicons::bs_icon("clipboard2-check", size = "2rem"), tags$p(class = "mt-2", "Choose the items on the left and press ", tags$b("Run full workflow"), ". Each step then gets its own tab.")))
      }
      navset_card_tab(
        id = ns("psy_tabs"),
        nav_panel("Overview", uiOutput(ns("tab_overview"))),
        nav_panel("1 · EFA", uiOutput(ns("tab_efa"))),
        nav_panel("2 · EGA", uiOutput(ns("tab_ega"))),
        nav_panel("3 · Final structure", uiOutput(ns("tab_structure"))),
        nav_panel("4 · CFA", uiOutput(ns("tab_cfa"))),
        nav_panel("5 · Validity", uiOutput(ns("tab_validity"))),
        nav_panel("6 · Invariance", uiOutput(ns("tab_invariance"))),
        nav_panel("7 · Group differences", uiOutput(ns("tab_groups"))),
        nav_panel("Write-up", uiOutput(ns("tab_writeup")))
      )
    })

    # shown in a result tab whose stage was set to 0% of the sample
    skipped_note <- function(stage, why)
      div(class = "alert alert-secondary", bsicons::bs_icon("skip-forward"), tags$b(paste0(" ", stage, " was skipped. ")), why,
          " Run the workflow again with a share above 0 for this stage if you want it.")

    dt <- function(df, ...) DT::datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 50, scrollX = TRUE), class = "compact stripe", ...)

    fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "< .001", formatC(p, format = "f", digits = 3)))

    # tint every cell of the rows whose `flag_col` equals `bad` (cell level: the table's own cell backgrounds paint over a row style)
    flag_rows <- function(widget, df, flag_col, bad, color = "#f6dcd2")
      DT::formatStyle(widget, columns = names(df), valueColumns = flag_col, backgroundColor = DT::styleEqual(bad, color))

    # ----- Overview -----
    output$tab_overview <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res)
      st <- res$structure; n <- res$n
      has_efa <- !is.null(res$efa); has_cfa <- !is.null(res$cfa)
      conv <- c(
        if (has_efa) sprintf("EFA (parallel analysis) suggests %d factor%s; EGA finds %d communit%s.", res$efa$n_parallel, if (res$efa$n_parallel == 1) "" else "s",
                             res$ega$n_communities, if (res$ega$n_communities == 1) "y" else "ies")
        else sprintf("EGA finds %d communit%s. There was no EFA sample, so the structure rests on the network analysis alone.", res$ega$n_communities, if (res$ega$n_communities == 1) "y" else "ies"),
        if (has_efa) { if (isTRUE(st$efa_ega_agree)) "After removing flagged items, EFA and EGA give the same grouping of items." else "After removing flagged items, EFA and EGA group the items differently: look at the Final structure tab." },
        if (!has_cfa) "There was no CFA sample, so the structure has not been tested in independent data.",
        if (has_cfa) overfit_note(res$cfa$indices[["chisq"]], res$cfa$indices[["df"]], res$cfa$indices[["tli"]],
                                  tryCatch(lavaan::lavInspect(res$cfa$fit, "npar"), error = function(e) NA), res$cfa$n),
        if (!is.null(res$ega_alt) && res$ega_alt$n_communities != res$ega$n_communities)
          sprintf("The sensitivity check (%s + %s) finds %d communities, not %d. Report this.", res$ega_alt$model, tools::toTitleCase(res$ega_alt$algorithm), res$ega_alt$n_communities, res$ega$n_communities))
      ix <- res$cfa$indices
      tagList(
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          value_box(title = "Respondents", value = n[["all"]], showcase = bsicons::bs_icon("people"), theme = "secondary"),
          value_box(title = "EFA · EGA · CFA samples", value = paste(ifelse(n[c("EFA", "EGA", "CFA")] == 0, "skipped", n[c("EFA", "EGA", "CFA")]), collapse = " · "), showcase = bsicons::bs_icon("diagram-3"), theme = "secondary"),
          value_box(title = "Items kept", value = sprintf("%d of %d", length(st$keep), length(res$items)), showcase = bsicons::bs_icon("list-check"), theme = "secondary"),
          if (has_cfa) value_box(title = "CFA fit (CFI / RMSEA)", value = sprintf("%s / %s", .psy_f(ix["cfi"], 3), .psy_f(ix["rmsea"], 3)),
                                 showcase = bsicons::bs_icon("bullseye"), theme = if (ix["cfi"] >= .95 && ix["rmsea"] <= .06) "success" else if (ix["cfi"] >= .90) "warning" else "danger")
          else value_box(title = "CFA fit (CFI / RMSEA)", value = "skipped", showcase = bsicons::bs_icon("bullseye"), theme = "secondary")
        ),
        tags$ul(class = "mt-3", lapply(Filter(Negate(is.null), conv), tags$li)),
        interpret_note(
          interpret = c(if (has_efa) "Agreement between the factor-analytic and the network solution is the main evidence of a robust structure. Disagreement is informative, not a failure: it usually means weakly separated dimensions or a few ambiguous items."
                        else "With no EFA sample the structure comes from the network analysis alone, so there is no second method to compare it with. Check the bootstrap stability before trusting it.",
                        if (has_cfa) "The confirmatory model was tested in people who were not used to find the structure, so its fit is an honest test."
                        else "Without a confirmatory sample, treat this structure as exploratory: it was found and described in the same data."),
          report = paste0("Dimensionality was examined with ", if (has_efa) "exploratory factor analysis and " else "", "exploratory graph analysis",
                          if (has_efa) " in independent samples" else "", if (has_cfa) ", and the resulting structure was confirmed in an independent sample." else "."),
          ref_keys = c("anyan_2026"))
      )
    })

    # ----- EFA -----
    output$tab_efa <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res); e <- res$efa
      if (is.null(e)) return(skipped_note("EFA", "The EFA sample was set to 0%. The structure comes from the EGA alone."))
      tagList(
        tags$p(sprintf("Sample 1 (n = %d), %s correlations, weighted least squares, promax rotation. KMO = %s; Bartlett's chi-square(%d) = %s, p %s.",
                       e$n, e$correlation, .psy_f(e$kmo), e$bartlett$df, formatC(e$bartlett$chisq, format = "f", digits = 2), .psy_p(e$bartlett$p))),
        tags$p(sprintf("Factors suggested: Kaiser criterion %d, parallel analysis %d. %d retained.", e$n_kaiser, e$n_parallel, e$nfactors)),
        layout_columns(col_widths = c(6, 6),
          div(plotOutput(ns("psy_scree"), height = "340px"), figure_download_ui(ns, "dl_psy_scree")),
          div(tags$b("Fit by number of factors"), DTOutput(ns("psy_efa_fit")))),
        tags$h6(class = "mt-3", "Loadings"),
        DTOutput(ns("psy_efa_load")),
        div(class = "small text-muted mt-2", "Highlighted rows are flagged: primary loading below .40 or a second loading of .30 or more.")
      )
    })
    scree_plot <- reactive({ res <- rv$psy_result; req(res); psy_plot_scree(res$efa) })
    output$psy_scree <- renderPlot(scree_plot())
    output$psy_efa_fit <- renderDT({
      f <- rv$psy_result$efa$fit_by_k
      dt(data.frame(Factors = f$factors, `Chi-square` = round(f$chisq, 1), df = f$df, RMSEA = round(f$RMSEA, 3), TLI = round(f$TLI, 3), RMSR = round(f$RMSR, 3), check.names = FALSE))
    })
    output$psy_efa_load <- renderDT({
      e <- rv$psy_result$efa
      fl <- e$flags
      tab <- data.frame(Item = rownames(e$loadings), e$loadings, h2 = e$h2, `Second loading` = fl$second, Flag = ifelse(fl$flag, "yes", ""), check.names = FALSE)
      flag_rows(DT::formatRound(dt(tab), c(colnames(e$loadings), "h2", "Second loading"), 2), tab, "Flag", "yes")
    })

    # ----- EGA -----
    output$tab_ega <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res); g <- res$ega
      b <- g$bootstrap
      tagList(
        tags$p(sprintf("%s (n = %d), %s + %s. %d communit%s%s.", .psy_cap(psy_sample_label(res, "EGA")), g$n, if (g$model == "glasso") "EBICglasso" else "TMFG", tools::toTitleCase(g$algorithm),
                       g$n_communities, if (g$n_communities == 1) "y" else "ies",
                       if (!is.null(b)) sprintf("; %s %s bootstrap replicates, median %s dimensions", format(g$boot_iter, big.mark = ","), g$boot_type, b$median) else "")),
        layout_columns(col_widths = c(6, 6),
          div(plotOutput(ns("psy_ega_net"), height = "380px"), figure_download_ui(ns, "dl_psy_net")),
          div(plotOutput(ns("psy_ega_stab"), height = "380px"), figure_download_ui(ns, "dl_psy_stab"))),
        layout_columns(col_widths = c(7, 5), div(tags$b("Items"), DTOutput(ns("psy_ega_items"))),
                       div(tags$b("Dimensions"), DTOutput(ns("psy_ega_dims")))),
        if (!is.null(res$ega_alt)) tagList(
          tags$h6(class = "mt-3", "Sensitivity: TMFG network + Louvain communities"),
          tags$p(sprintf("%d communit%s. %s", res$ega_alt$n_communities, if (res$ega_alt$n_communities == 1) "y" else "ies",
                         if (res$ega_alt$n_communities == g$n_communities && identical(unname(res$ega_alt$membership), unname(g$membership))) "Same grouping as the main solution." else "The grouping differs from the main solution.")),
          layout_columns(col_widths = c(6, 6), plotOutput(ns("psy_alt_net"), height = "340px"), plotOutput(ns("psy_alt_stab"), height = "340px"))
        ),
        interpret_note(
          interpret = c("Item stability is how often an item landed in the same community across bootstrap replicates; below .75 means the item does not belong reliably to one dimension. Structural consistency is how often the whole set of items replicated as a dimension.",
                        "Network loadings are the network version of factor loadings. A parametric bootstrap resamples from the fitted network and so favours the fitted structure; a resampling bootstrap is the stricter check."),
          report = "Exploratory graph analysis with the EBICglasso estimator and the Walktrap algorithm identified K dimensions; bootstrap EGA showed high structural consistency and item stability.",
          ref_keys = c("golino_ega", "christensen_bootega"))
      )
    })
    net_plot  <- function(x) tryCatch(plot(x$ega), error = function(e) NULL)
    stab_plot <- function(x) tryCatch(psy_plot_stability(x), error = function(e) NULL)
    print_or_note <- function(p) if (is.null(p)) { plot.new(); text(.5, .5, "Plot unavailable (run with a bootstrap).") } else print(p)
    output$psy_ega_net  <- renderPlot(print_or_note(net_plot(rv$psy_result$ega)))
    output$psy_ega_stab <- renderPlot(print_or_note(stab_plot(rv$psy_result$ega)))
    output$psy_alt_net  <- renderPlot(print_or_note(net_plot(rv$psy_result$ega_alt)))
    output$psy_alt_stab <- renderPlot(print_or_note(stab_plot(rv$psy_result$ega_alt)))
    output$psy_ega_items <- renderDT({
      i <- rv$psy_result$ega$items
      DT::formatRound(DT::formatRound(dt(data.frame(Item = i$item, Community = i$community, `Item stability` = i$stability, `Network loading` = i$network_loading, check.names = FALSE)), "Item stability", 3), "Network loading", 2)
    })
    output$psy_ega_dims <- renderDT({
      d <- rv$psy_result$ega$dimensions
      DT::formatRound(dt(data.frame(Community = d$community, Items = d$items, `Structural consistency` = d$structural_consistency, check.names = FALSE)), "Structural consistency", 3)
    })

    # ----- Final structure -----
    output$tab_structure <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res); st <- res$structure
      has_efa <- !is.null(res$efa); has_cfa <- !is.null(res$cfa)
      tagList(
        tags$p(if (has_efa) "Items leave the structure when the EFA flags them (primary loading below .40 or a second loading of .30 or more), or when the EGA gives them stability below .75 or a network loading below .15. The remaining items form the EGA communities."
               else "With no EFA sample, items leave the structure only when the EGA gives them stability below .75 or a network loading below .15. The remaining items form the EGA communities."),
        DTOutput(ns("psy_struct_tab")),
        tags$hr(),
        tags$h6("Edit the structure"),
        tags$p(class = "small text-muted", if (has_cfa) "Bring an item back or take one out, name the factors, and re-run the confirmatory steps. Nothing before this point is recomputed."
                                           else "Bring an item back or take one out and name the factors. There is no confirmatory sample, so nothing is re-tested."),
        checkboxGroupInput(ns("psy_keep"), "Items kept:", choices = res$items, selected = st$keep, inline = TRUE),
        textInput(ns("psy_factor_names"), "Factor names, comma separated, in the order shown above:", value = paste(names(st$factors), collapse = ", "), width = "100%"),
        actionButton(ns("psy_refit"), if (has_cfa) "Re-run CFA, validity, invariance" else "Update the structure", class = "btn-outline-primary", icon = icon("rotate")),
        if (has_efa) tagList(
          tags$hr(),
          tags$h6("How stable are these decisions?"),
          tags$p(class = "small text-muted", "The split is random, so an item that is only just over a cut-off can be removed in one split and kept in another. This repeats the split, the EFA and the EGA (without the bootstrap) many times and shows how often each item is flagged."),
          div(class = "d-flex gap-3 align-items-end flex-wrap",
              numericInput(ns("psy_robust_n"), "Number of random splits:", value = 30, min = 5, max = 200, step = 5, width = "200px"),
              actionButton(ns("psy_robust_run"), "Check stability", class = "btn-outline-primary mb-3", icon = icon("shuffle"))),
          uiOutput(ns("psy_robust_ui")))
      )
    })

    observeEvent(input$psy_robust_run, {
      res <- rv$psy_result; req(res)
      n <- max(5L, min(200L, as.integer(input$psy_robust_n %||% 30L)))
      d <- prep_data(res$group)
      out <- tryCatch(withProgress(message = "Repeating the splits", value = 0, psy_split_robustness(
        d, res$items, nfactors = res$efa$nfactors, ref_membership = res$ega$membership, props = res$props %||% c(EFA = .3, EGA = .3, CFA = .4),
        strata = res$strata, n_splits = n, seed = 1000L, progress = function(i, k) setProgress(value = i / k, message = sprintf("Split %d of %d", i, k)))),
        error = function(e) { showNotification(paste("Stability check:", conditionMessage(e)), type = "error", duration = NULL); NULL })
      if (is.null(out)) return()
      res$robustness <- out; store_result(res)
    })

    output$psy_robust_ui <- renderUI({
      r <- rv$psy_result$robustness
      if (is.null(r)) return(NULL)
      tagList(
        tags$p(class = "small", sprintf("%d random splits. Number of EGA communities found: %s.", r$n_ok,
                                        paste(sprintf("%s in %d", names(r$ega_k), as.integer(r$ega_k)), collapse = "; "))),
        DTOutput(ns("psy_robust_tab")),
        div(class = "small text-muted mt-2", "Flagged = the EFA flags the item (primary loading below .40 or a second loading of .30 or more). Agreement = how closely the EGA grouping of the item's neighbours matches the main solution (1 = identical). An item flagged in about half the splits is a coin flip: report it, but do not build a conclusion on it.")
      )
    })
    output$psy_robust_tab <- renderDT({
      r <- rv$psy_result$robustness; req(r)
      s <- r$summary
      tab <- data.frame(Item = s$item, `Flagged by EFA` = s$flagged, `...for a cross-loading` = s$cross_loading, `...for a low loading` = s$low_loading,
                        `Median primary loading` = s$median_primary, `Median second loading` = s$median_second, `EGA agreement` = s$ega_agreement, check.names = FALSE)
      w <- DT::formatPercentage(dt(tab), c("Flagged by EFA", "...for a cross-loading", "...for a low loading"), 0)
      w <- DT::formatRound(w, c("Median primary loading", "Median second loading", "EGA agreement"), 2)
      DT::formatStyle(w, columns = names(tab), valueColumns = "Flagged by EFA", backgroundColor = DT::styleInterval(.4999, c("transparent", "#f6dcd2")))
    })
    output$psy_struct_tab <- renderDT({
      t <- rv$psy_result$structure$table
      tab <- data.frame(Item = t$item, `EFA factor` = t$efa_factor, `Primary loading` = round(t$efa_primary, 2), `Second loading` = round(t$efa_second, 2),
                        `EGA community` = t$ega_community, `Item stability` = round(t$ega_stability, 3), `Network loading` = round(t$ega_network_loading, 2),
                        Kept = ifelse(t$removed, "no", "yes"), Reason = t$reason, check.names = FALSE)
      if (is.null(rv$psy_result$efa)) tab <- tab[, !names(tab) %in% c("EFA factor", "Primary loading", "Second loading")]
      flag_rows(dt(tab), tab, "Kept", "no")
    })

    # ----- CFA -----
    output$tab_cfa <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res)
      if (is.null(res$cfa)) return(skipped_note("The CFA", "The CFA sample was set to 0%, so the structure has not been tested in independent data."))
      tagList(
        tags$p(sprintf("%s (n = %d), %s.", .psy_cap(psy_sample_label(res, "CFA")), res$cfa$n, if (res$cfa$ordered) "WLSMV on ordinal items, robust fit indices" else "robust ML")),
        tags$b("Model comparison"), DTOutput(ns("psy_cfa_cmp")),
        layout_columns(col_widths = c(6, 6), class = "mt-3",
          div(tags$b("Standardised loadings"), plotOutput(ns("psy_load_plot"), height = "360px"), figure_download_ui(ns, "dl_psy_load")),
          div(tags$b("Reliability and discriminant validity"), DTOutput(ns("psy_cfa_rel")),
              if (!is.null(res$cfa$factor_cor)) tagList(tags$b(class = "d-block mt-3", "Factor correlations"), DTOutput(ns("psy_cfa_phi"))))),
        interpret_note(
          interpret = c(overfit_note(res$cfa$indices[["chisq"]], res$cfa$indices[["df"]], res$cfa$indices[["tli"]],
                                     tryCatch(lavaan::lavInspect(res$cfa$fit, "npar"), error = function(e) NA), res$cfa$n),
                        "Good fit is usually read as CFI and TLI near or above .95, RMSEA at or below .06 and SRMR at or below .08. The robust versions are reported (with WLSMV they estimate the values maximum likelihood would give for continuous data; Savalei, 2021); the scaled versions that software often prints look better than they are. The chi-square is almost always significant in large samples and is not used alone.",
                        "AVE above MSV for every factor supports discriminant validity. Compare the final structure with the pre-specified one: the models use different items, so the comparison is descriptive."),
          report = "The model fitted well (chi-square(df) = x, p = .xx; CFI = .xx; TLI = .xx; RMSEA = .xx [.xx, .xx]; SRMR = .xx).",
          ref_keys = c("anyan_2026", "wu_estabrook", "preacher_parsimony", "maccallum_1992", "bentler_chou"))
      )
    })
    output$psy_cfa_cmp <- renderDT({
      cmp <- rv$psy_result$cfa_compare
      if (is.null(cmp)) { ix <- rv$psy_result$cfa$indices; cmp <- data.frame(model = "Final structure", items = length(rv$psy_result$structure$keep), factors = length(rv$psy_result$structure$factors), t(ix)) }
      dt(psy_compare_table(cmp))
    })
    loadings_plot <- reactive({ res <- rv$psy_result; req(res); psy_plot_loadings(res$cfa) })
    output$psy_load_plot <- renderPlot(loadings_plot())
    output$psy_cfa_rel <- renderDT({
      r <- rv$psy_result$cfa$reliability
      DT::formatRound(dt(data.frame(Factor = r$factor, Items = r$items, Alpha = r$alpha, `Composite reliability` = r$composite_reliability,
                                    AVE = r$AVE, MSV = r$MSV, `AVE > MSV` = ifelse(r$discriminant_ok, "yes", "no"), check.names = FALSE)),
                      c("Alpha", "Composite reliability", "AVE", "MSV"), 2)
    })
    output$psy_cfa_phi <- renderDT({
      p <- rv$psy_result$cfa$factor_cor; req(p)
      DT::formatRound(dt(cbind(Factor = rownames(p), as.data.frame(p))), colnames(p), 2)
    })

    # ----- Validity -----
    output$tab_validity <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res)
      if (is.null(res$cfa)) return(skipped_note("Validity", "It is tested in the CFA sample, which was set to 0%."))
      if (is.null(res$validity))
        return(div(class = "alert alert-info", "Choose related measures in the setup panel (for example a scale that should correlate with this one) and run the workflow again."))
      crit <- names(res$criteria_map %||% character())
      tagList(
        tags$p(sprintf("Spearman correlations between factor scores (item means) and the related measures in %s, Holm-adjusted across all tests. Stars show adjusted significance.", psy_sample_label(res, "CFA"))),
        plotOutput(ns("psy_val_plot"), height = paste0(120 + 46 * length(unique(res$validity$score)), "px")),
        figure_download_ui(ns, "dl_psy_val"),
        DTOutput(ns("psy_val_tab")),
        tags$hr(),
        tags$h6("Incremental validity"),
        tags$p(class = "small text-muted", "Does the scale explain more of an outcome than an established measure already does? Hierarchical regression on standardised scores."),
        layout_columns(col_widths = c(4, 5, 3),
          selectInput(ns("psy_inc_outcome"), "Outcome:", choices = crit),
          selectizeInput(ns("psy_inc_base"), "Step 1 (established measure):", choices = crit, multiple = TRUE),
          div(class = "pt-4", actionButton(ns("psy_inc_run"), "Test", class = "btn-outline-primary w-100"))),
        DTOutput(ns("psy_inc_tab"))
      )
    })
    output$psy_val_plot <- renderPlot({ v <- rv$psy_result$validity; req(v); psy_plot_validity(v) })
    output$psy_val_tab <- renderDT({
      v <- rv$psy_result$validity; req(v)
      DT::formatRound(dt(data.frame(Score = v$score, Criterion = v$criterion, n = v$n, r = v$r, `95% CI` = sprintf("[%.2f, %.2f]", v$lower, v$upper),
                                    p = fmt_p(v$p), `p (Holm)` = fmt_p(v$p_adjusted), check.names = FALSE)), "r", 2)
    })
    observeEvent(input$psy_inc_run, {
      res <- rv$psy_result; req(res)
      out <- input$psy_inc_outcome; base <- setdiff(input$psy_inc_base, out)
      if (is.null(out) || !length(base)) { showNotification("Choose an outcome and at least one step-1 measure.", type = "warning"); return() }
      cm <- res$criteria_map
      d <- cbind(res$s3, res$scores)
      rows <- lapply(names(res$scores), function(s) tryCatch(psy_incremental(d, unname(cm[out]), unname(cm[base]), s), error = function(e) NULL))
      rows <- do.call(rbind, Filter(Negate(is.null), rows))
      if (is.null(rows)) return()
      rows$outcome <- out; rows$base <- paste(base, collapse = " + ")
      res$incremental <- rows; store_result(res)
    })
    output$psy_inc_tab <- renderDT({
      r <- rv$psy_result$incremental; req(r)
      dt(data.frame(Added = r$added, n = r$n, `R2 step 1` = round(r$R2_base, 3), `R2 step 2` = round(r$R2_full, 3), `Delta R2` = round(r$delta_R2, 3),
                    beta = round(r$beta, 2), F = round(r$F, 2), p = fmt_p(r$p), check.names = FALSE))
    })

    # ----- Invariance -----
    output$tab_invariance <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res)
      if (is.null(res$cfa)) return(skipped_note("Invariance", "It is tested in the CFA sample, which was set to 0%."))
      if (is.null(res$group))
        return(div(class = "alert alert-info", "Choose a grouping variable in the setup panel (for example gender or site) and run the workflow again."))
      inv <- res$invariance
      if (is.null(inv) || !is.null(inv$error))
        return(div(class = "alert alert-warning", tags$b("Invariance could not be estimated. "), inv$error %||% "", tags$br(),
                   "This usually means a group is too small, or one response category is empty in a group."))
      tagList(
        tags$p(sprintf("Groups in %s: %s. Highest level supported: %s.", psy_sample_label(res, "CFA"), paste(sprintf("%s (n = %d)", names(inv$n_per_group), as.integer(inv$n_per_group)), collapse = ", "), tolower(inv$highest_accepted))),
        DTOutput(ns("psy_inv_tab")),
        if (length(inv$merged)) div(class = "small text-muted mt-2", "Sparse response categories were merged (fewer than 5 people in a group) for: ", paste(inv$merged, collapse = ", "), "."),
        div(class = "alert alert-warning small mt-3", bsicons::bs_icon("exclamation-triangle"), tags$b(" Reading the threshold step. "),
            "In the threshold-only model the latent means are fixed to zero and variances to one in every group (Wu & Estabrook), so a large true difference in latent means can show up as threshold misfit. Compare it with the overall scalar-versus-configural change: ",
            sprintf("dCFI = %s, dRMSEA = %s (%s).", .psy_f(inv$overall$dCFI, 3), .psy_f(inv$overall$dRMSEA, 3), tolower(inv$overall$decision))),
        div(class = "small text-muted mt-2", "Configural model. ", overfit_note(inv$table$chisq[1], inv$table$df[1], inv$table$tli[1])),
        tags$b(class = "d-block mt-3", "The final model in each group alone"), DTOutput(ns("psy_inv_groups")),
        interpret_note(
          interpret = c("Configural invariance means the same factors and items pattern fit in every group. Thresholds, loadings and intercepts are then constrained to be equal, step by step. A step is rejected only when CFI drops by .005 or more AND RMSEA rises by .010 or more (Chen, 2007), the rule used by Anyan et al.",
                        "Scalar invariance is what makes latent mean comparisons across groups meaningful. If a step is rejected, group differences on that scale may reflect how the groups use the scale rather than real differences."),
          report = "Measurement invariance was supported across (groups) up to the scalar level (all dCFI > -.005 or dRMSEA < .010).",
          ref_keys = c("wu_estabrook", "chen_2007"))
      )
    })
    output$psy_inv_tab <- renderDT({
      t <- rv$psy_result$invariance$table; req(t)
      tab <- data.frame(Step = t$step, `Chi-square` = round(t$chisq, 2), df = t$df,
                        RMSEA = sprintf("%.3f [%.3f, %.3f]", t$rmsea, t$rmsea_lo, t$rmsea_hi),
                        CFI = round(t$cfi, 3), TLI = round(t$tli, 3), `Compared with` = ifelse(is.na(t$compared_with), "", t$compared_with),
                        ddf = ifelse(is.na(t$ddf), "", t$ddf), dCFI = ifelse(is.na(t$dCFI), "", sprintf("%+.3f", t$dCFI)), dRMSEA = ifelse(is.na(t$dRMSEA), "", sprintf("%+.3f", t$dRMSEA)),
                        Decision = ifelse(is.na(t$decision), "", t$decision), check.names = FALSE)
      flag_rows(dt(tab), tab, "Decision", "Reject")
    })
    output$psy_inv_groups <- renderDT({
      p <- rv$psy_result$invariance$per_group; req(p)
      dt(data.frame(Group = p$group, n = p$n, `Chi-square` = round(p$chisq, 2), df = p$df,
                    RMSEA = sprintf("%.3f [%.3f, %.3f]", p$rmsea, p$rmsea_lo, p$rmsea_hi), CFI = round(p$cfi, 3), TLI = round(p$tli, 3), check.names = FALSE))
    })

    # ----- Group differences + the correlation-difference matrix -----
    output$tab_groups <- renderUI({
      res_key(); res <- isolate(rv$psy_result); req(res)
      if (is.null(res$cfa)) return(skipped_note("Group differences", "They are compared in the CFA sample, which was set to 0%."))
      if (is.null(res$group)) return(div(class = "alert alert-info", "Choose a grouping variable in the setup panel and run the workflow again."))
      gd <- res$group_diffs
      tagList(
        if (is.null(gd)) div(class = "alert alert-info", "Mean differences need exactly two groups. Choose two in the setup panel.") else tagList(
          tags$p(sprintf("Welch t-tests on item-mean scores in %s; difference and d are %s minus %s; p-values are Holm-adjusted.", psy_sample_label(res, "CFA"), gd$group2[1], gd$group1[1])),
          layout_columns(col_widths = c(7, 5), DTOutput(ns("psy_gd_tab")), div(plotOutput(ns("psy_gd_plot"), height = "300px"), figure_download_ui(ns, "dl_psy_gd"))),
          if (!is.null(res$invariance$highest_accepted) && !identical(res$invariance$highest_accepted, "Scalar"))
            div(class = "alert alert-warning small mt-2", "Scalar invariance was not reached, so differences in means may partly reflect how the groups use the scale.")),
        tags$hr(),
        tags$h6("Where do the groups differ in how items relate?"),
        div(class = "d-flex gap-3 flex-wrap align-items-end",
            radioButtons(ns("psy_gm_what"), NULL, inline = TRUE, choices = c("Items" = "items", "Scores and related measures" = "scores"), selected = "items"),
            radioButtons(ns("psy_gm_adjust"), NULL, inline = TRUE, choices = c("No correction" = "none", "Holm" = "holm", "FDR" = "fdr"), selected = "none")),
        uiOutput(ns("psy_gm"))
      )
    })
    output$psy_gd_tab <- renderDT({
      g <- rv$psy_result$group_diffs; req(g)
      dt(data.frame(Score = g$score, `Mean 1` = round(g$mean1, 2), `Mean 2` = round(g$mean2, 2), Difference = round(g$diff, 2), t = round(g$t, 2), df = round(g$df),
                    `p (Holm)` = fmt_p(g$p_adjusted), d = round(g$d, 2), `95% CI` = sprintf("[%.2f, %.2f]", g$d_lower, g$d_upper), check.names = FALSE))
    })
    output$psy_gd_plot <- renderPlot({ g <- rv$psy_result$group_diffs; req(g); psy_plot_effects(g) })
    output$psy_gm <- renderUI({
      res <- rv$psy_result; req(res, res$group)
      d <- res$s3
      lv <- unique(as.character(stats::na.omit(d[[res$group]])))
      if (length(lv) != 2) return(div(class = "text-muted small", "The matrix compares exactly two groups."))
      vars <- if (identical(input$psy_gm_what, "scores")) {
        sc <- res$scores; names(sc) <- paste0("score: ", names(sc)); d <- cbind(d, sc)
        c(paste0("score: ", names(res$scores)), unname(res$criteria_map %||% character()))
      } else unlist(res$structure$factors, use.names = FALSE)
      vars <- vars[vars %in% names(d)]
      validate(need(length(vars) >= 2, "Not enough variables for a matrix."))
      lab <- if (identical(input$psy_gm_what, "scores")) vars else vars
      x <- tryCatch(group_matrix_data(d, vars, res$group, labels = lab, groups = sort(lv), method = "spearman", adjust = input$psy_gm_adjust %||% "none"),
                    error = function(e) NULL)
      req(x)
      group_matrix_iframe(group_matrix_html(x, title = "Correlations by group", lang = rv$app_language %||% "en"), length(vars))
    })

    # ----- Write-up and downloads -----
    output$tab_writeup <- renderUI({
      res <- rv$psy_result; req(res)
      tagList(
        div(class = "d-flex gap-2 flex-wrap mb-3",
            downloadButton(ns("dl_psy_xlsx"), "Tables (Excel)", class = "btn-sm btn-outline-primary"),
            downloadButton(ns("dl_psy_txt"), "Methods + results text", class = "btn-sm btn-outline-secondary"),
            downloadButton(ns("dl_psy_script"), "R script (this analysis)", class = "btn-sm btn-outline-secondary")),
        div(class = "alert alert-info small", bsicons::bs_icon("info-circle"), " A draft written from the numbers above. Check every sentence against the tables and adapt it to your study before it goes in a manuscript."),
        tags$h6("Methods"), lapply(psy_methods_text(res), tags$p),
        tags$h6(class = "mt-3", "Results"), lapply(psy_results_text(res), tags$p),
        tags$h6(class = "mt-3", "Tables"),
        lapply(names(psy_tables(res)), function(nm) tagList(tags$b(nm), DT::datatable(psy_tables(res)[[nm]], rownames = FALSE, options = list(dom = "t", pageLength = 50, scrollX = TRUE), class = "compact stripe")))
      )
    })
    output$dl_psy_xlsx <- downloadHandler(
      filename = function() plain_filename("EGA pipeline tables", "xlsx"),
      content = function(file) {
        tabs <- psy_tables(rv$psy_result)
        wb <- openxlsx::createWorkbook()
        for (nm in names(tabs)) {
          sh <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", "", nm), 1, 31)
          openxlsx::addWorksheet(wb, sh); openxlsx::writeData(wb, sh, tabs[[nm]])
        }
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      })
    output$dl_psy_txt <- downloadHandler(
      filename = function() plain_filename("EGA pipeline methods and results", "txt"),
      content = function(file) {
        res <- rv$psy_result
        writeLines(c("METHODS", "", psy_methods_text(res), "", "RESULTS", "", psy_results_text(res)), file, useBytes = TRUE)
      })
    output$dl_psy_script <- downloadHandler(
      filename = function() plain_filename("EGA pipeline script", "R"),
      content = function(file) writeLines(psy_replication_script(rv$psy_result, input$psy_items), file, useBytes = TRUE))

    # figures
    reg <- function(id, label, draw, w = 7, h = 5)
      register_figure_downloads(output, id, rv, filename = function(ext) plain_filename(label, ext), draw = draw, width = w, height = h, label = label)
    reg("dl_psy_scree", "Scree and parallel analysis", function() print(scree_plot()), 7, 5)
    reg("dl_psy_net",   "EGA network", function() print(net_plot(rv$psy_result$ega)), 7, 6)
    reg("dl_psy_stab",  "EGA item stability", function() print(stab_plot(rv$psy_result$ega)), 7, 6)
    reg("dl_psy_load",  "CFA standardised loadings", function() print(loadings_plot()), 7, 5)
    reg("dl_psy_val",   "Validity correlations", function() print(psy_plot_validity(rv$psy_result$validity)), 7, 5)
    reg("dl_psy_gd",    "Group differences", function() print(psy_plot_effects(rv$psy_result$group_diffs)), 7, 4)
  })
}

# helper: node label (falls back to the variable name)
node_label_for <- function(rv, v) {
  lab <- tryCatch(rv$var_manifest[[v]]$label, error = function(e) NULL)
  if (is.null(lab) || !nzchar(lab)) v else lab
}
