#' @include mod_decisionlog.R
NULL

# Home — landing page: what is this, what should I do next, what is done.
# Read-only view over the shared `rv`; all actions are navigation or the
# "run standard analysis" pipeline (see mod_pipeline.R).

homeUI <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("hero")),
    uiOutput(ns("resume")),
    tags$h2(class = "cl-section-title", "What would you like to do?"),
    uiOutput(ns("goals")),
    tags$h2(class = "cl-section-title", "Your workflow"),
    uiOutput(ns("workflow")),
    uiOutput(ns("recent_projects"))
  )
}

.home_nav_btn <- function(value, ...) {
  tags$button(type = "button", class = "cl-card-link",
              onclick = sprintf("Cleome.go('%s')", value), ...)
}

homeServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {

    output$hero <- renderUI({
      has_data <- !is.null(rv$data)
      div(
        class = "cl-hero",
        tags$h1(if (has_data) "Welcome back" else "Map how your variables connect"),
        tags$p(
          if (has_data)
            "Your data is loaded. Pick up where you left off below, or run the whole standard analysis in one click."
          else
            "Cleome guides you from raw data to a publication-ready psychological network — with plain-language help on every setting. No coding needed."
        ),
        if (!has_data) tagList(
          tags$button(type = "button", class = "btn btn-light btn-lg",
                      onclick = "Shiny.setInputValue('home_example', 'combined', {priority:'event'})",
                      bsicons::bs_icon("lightning-charge-fill"), " Try an example dataset"),
          tags$button(type = "button", class = "btn btn-outline-light btn-lg",
                      onclick = "Cleome.go('import')",
                      bsicons::bs_icon("upload"), " Upload my data")
        ) else tagList(
          tags$button(type = "button", class = "btn btn-light btn-lg",
                      onclick = "Shiny.setInputValue('pipeline_open', Math.random(), {priority:'event'})",
                      bsicons::bs_icon("play-fill"), " Run standard analysis"),
          tags$button(type = "button", class = "btn btn-outline-light btn-lg",
                      onclick = "Cleome.go('estimation')",
                      "Estimate manually ", bsicons::bs_icon("arrow-right"))
        )
      )
    })

    output$resume <- renderUI({
      if (is.null(rv$data)) {
        return(tagList(
          tags$h2(class = "cl-section-title", "Start with an example"),
          div(class = "cl-grid",
            lapply(list(
              list("phq9", "PHQ-9 · Depression", "500 people, 9 symptom items. The classic single-questionnaire network."),
              list("gad7", "GAD-7 · Anxiety", "500 people, 7 anxiety items."),
              list("combined", "PHQ-9 + GAD-7", "Two questionnaires together — ideal for communities and bridge analysis."),
              list("synthetic", "Synthetic · known structure", "Simulated data with a known 2-community structure, for checking your intuition.")
            ), function(ex) {
              tags$button(type = "button", class = "cl-card-link",
                onclick = sprintf("Shiny.setInputValue('home_example', '%s', {priority:'event'})", ex[[1]]),
                div(class = "cl-card-icon", bsicons::bs_icon("database")),
                div(class = "cl-card-title", ex[[2]]),
                div(class = "cl-card-desc", ex[[3]]))
            })
          )
        ))
      }
      st <- nav_status(rv)
      nxt <- if (st[["estimation"]] == "ready") list("Estimate your network", "estimation", "Choose a method and fit the network.")
        else if (st[["stability"]] == "ready") list("Check stability", "stability", "Bootstrap before you interpret centrality.")
        else if (st[["centrality"]] == "ready") list("Look at centrality", "centrality", "Find the most influential nodes.")
        else if (st[["communities"]] == "ready") list("Detect communities", "communities", "Find clusters of connected nodes.")
        else if (st[["report"]] == "ready") list("Export your results", "report", "Download tables, figures and an APA-ready report.")
        else NULL
      if (is.null(nxt)) return(NULL)
      div(class = "alert alert-info d-flex align-items-center justify-content-between gap-3 mt-0",
          div(bsicons::bs_icon("compass"), tags$b(" Suggested next: "), nxt[[1]],
              tags$span(class = "text-muted ms-2", nxt[[3]])),
          tags$button(type = "button", class = "btn btn-primary btn-sm",
                      onclick = sprintf("Cleome.go('%s')", nxt[[2]]), "Go →"))
    })

    output$goals <- renderUI({
      goals <- list(
        list("estimation", "diagram-3", "Build & interpret a network", "Estimate the network, check stability, then find central nodes and communities."),
        list("diagnostics", "clipboard-data", "Check my data first", "Distributions, redundancy and correlations before modelling."),
        list("powercalc", "rulers", "Plan my sample size", "How many participants do I need? Works before you have data."),
        list("comparison", "arrow-left-right", "Compare groups", "Do networks differ between groups, samples or sub-scales?"),
        list("psychometrics", "clipboard2-check", "Validate a questionnaire", "Factor analysis and network analysis side by side, then CFA, validity and invariance."),
        list("dag", "diagram-2", "Explore directions", "Exploratory directed graphs (DAGs)."),
        list("report", "file-earmark-text", "Write it up", "APA-ready Word report, tables, figures and reproducibility bundle.")
      )
      div(class = "cl-grid",
        lapply(goals, function(g) .home_nav_btn(g[[1]],
          div(class = "cl-card-icon", bsicons::bs_icon(g[[2]])),
          div(class = "cl-card-title", g[[3]]),
          div(class = "cl-card-desc", g[[4]]))))
    })

    output$workflow <- renderUI({
      st <- nav_status(rv)
      core <- c("import", "diagnostics", "estimation", "visualize", "stability",
                "centrality", "communities", "bridge", "predictability", "report")
      state_txt <- c(done = "Done", stale = "Out of date — re-run", ready = "Ready", locked = "Needs earlier step")
      div(class = "cl-steps",
        lapply(core, function(v) {
          it <- NAV_ITEMS[[v]]
          s  <- st[[v]]
          tags$button(type = "button", class = "cl-step-row",
            onclick = sprintf("Cleome.go('%s')", v),
            tags$span(class = paste("cl-dot", s)),
            tags$span(class = "cl-step-name", it$label),
            tags$span(class = "cl-step-desc", it$short),
            tags$span(class = "cl-step-state", state_txt[[s]]))
        }))
    })

    output$recent_projects <- renderUI({
      projects <- tryCatch(list_saved_projects(project_store_dir()), error = function(e) NULL)
      if (is.null(projects) || nrow(projects) == 0) return(NULL)
      projects <- utils::head(projects[order(projects$SavedAt, decreasing = TRUE), ], 3)
      tagList(
        tags$h2(class = "cl-section-title", "Recent projects"),
        div(class = "cl-grid",
          lapply(seq_len(nrow(projects)), function(i) {
            p <- projects[i, ]
            tags$button(type = "button", class = "cl-card-link",
              onclick = sprintf("Shiny.setInputValue('project_action', 'load:%s', {priority:'event'})", p$Slug),
              div(class = "cl-card-icon", bsicons::bs_icon("folder2-open")),
              div(class = "cl-card-title", p$Name),
              div(class = "cl-card-desc", paste("Saved", format(p$SavedAt, "%b %d, %H:%M"))))
          }))
      )
    })
  })
}
