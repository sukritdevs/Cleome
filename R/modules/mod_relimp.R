
# ── UI ──────────────────────────────────────────────────────────────────────

relimpUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("relimp"),
    uiOutput(ns("gate_msg")),
    uiOutput(ns("relimp_content"))
  )
}

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })

    fit_result  <- reactiveVal(NULL)
    fit_error   <- reactiveVal(NULL)
    fit_running <- reactiveVal(FALSE)

    output$relimp_content <- renderUI({
      req(rv$data)
      df_all <- rv$analysis_data %||% rv$data
      num_cols <- colnames(df_all)[sapply(df_all, is.numeric)]
      req(length(num_cols) >= 3)

      tagList(

        card(
          class = "mt-3",
          card_header("Configure"),
          card_body(
            selectizeInput(ns("relimp_vars"), "Variables:",
                            choices = num_cols, selected = num_cols,
                            multiple = TRUE, options = list(plugins = list("remove_button"))),
            if (!requireNamespace("relaimpo", quietly = TRUE)) {
              div(class = "alert alert-warning",
                  bsicons::bs_icon("exclamation-triangle"),
                  " This tab requires the ", tags$code("relaimpo"), " package, which is not ",
                  "installed. Install it with ", tags$code('install.packages("relaimpo")'), ".")
            } else {
              actionButton(ns("run_relimp"), "Fit Relative Importance Network",
                           class = "btn-primary", icon = icon("play"))
            }
          )
        ),

        uiOutput(ns("relimp_progress_ui")),
      )
    })

    output$relimp_progress_ui <- renderUI({
      if (!fit_running()) return(NULL)
      div(class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
          tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
          "Fitting relative importance network — one regression per variable, so this can take a moment for larger variable sets.")
    })
