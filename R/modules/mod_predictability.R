# Module 9 — Predictability (Node R²)

#' Predictability (R²) ladder plot — same visual style as the Centrality and
#' Bridge ladder plots (a connecting line + one point per node, sorted low to
#' high), replacing the previous horizontal bar chart so all three "per-node
#' index" plots in this app look consistent. Top-level (not nested inside
#' predictabilityServer) so mod_reporting.R's figure bundle can call the
#' exact same function used on screen instead of a separately-hardcoded
#' look.
#' `sort_by` mirrors the "Node ordering" concept already offered on the
#' Centrality/Bridge ladder plots: "value" (R², the original/only behaviour
#' — sign has no meaning for R² so this is always in one direction),
#' "alpha" (alphabetical by node label), or "original" (the variable order
#' from Step 1/3, i.e. `node_order` as supplied — falls back to `value` if
#' `node_order` is NULL). `sort_dir` only affects "value" ordering.
build_predictability_ladder <- function(r2, text_size = 11, point_size = 2,
                                         line_width = 0.7, line_colour = "#3498db",
                                         sort_by = c("value", "alpha", "original"),
                                         sort_dir = c("asc", "desc"),
                                         node_order = NULL) {
  if (is.null(r2) || length(r2) == 0) return(NULL)
  sort_by  <- match.arg(sort_by)
  sort_dir <- match.arg(sort_dir)
  df <- data.frame(Node = names(r2), Value = as.numeric(r2), stringsAsFactors = FALSE)

  levels_ordered <- switch(sort_by,
    alpha    = sort(df$Node),
    original = if (!is.null(node_order) && all(df$Node %in% node_order)) {
                 node_order[node_order %in% df$Node]
               } else {
                 df$Node[order(df$Value)]  # fall back to value order
               },
    df$Node[order(df$Value)]  # "value" (default)
  )
  if (sort_by == "value" && sort_dir == "desc") levels_ordered <- rev(levels_ordered)

  df <- df[match(levels_ordered, df$Node), ]
  df$Node <- factor(df$Node, levels = levels_ordered)

  ggplot(df, aes(x = Value, y = Node, group = 1)) +
    geom_path(colour = line_colour, linewidth = line_width) +
    geom_point(colour = line_colour, size = point_size) +
    labs(x = "R² (Predictability)", y = NULL, title = "Node Predictability") +
    theme_bw(base_size = text_size) +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title    = element_text(face = "bold", size = text_size, hjust = 0.5),
      axis.text.y   = element_text(size = text_size - 1),
      axis.text.x   = element_text(size = text_size - 1, margin = margin(t = 4)),
      plot.margin   = margin(t = 6, r = 14, b = 12, l = 6)
    )
}

predictabilityUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("predictability"),
    uiOutput(ns("gate_msg")),
    uiOutput(ns("pred_content"))
  )
}

predictabilityServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$gate_msg <- renderUI({
      if (is.null(rv$network_object))
        div(class = "alert alert-info", icon("info-circle"),
            " Estimate a network in Estimate first.")
    })

    output$pred_content <- renderUI({
      req(rv$network_object)

      stale <- !is.null(rv$r2_values) &&
               !is.null(rv$predictability_est_id) &&
               rv$predictability_est_id != (rv$estimation_id %||% 0L)

      tagList(
        if (stale) stale_banner("Predictability (R²) results") else NULL,
        layout_sidebar(
          sidebar = sidebar(
            width = 260,
            selectInput(ns("pred_type"), "R² display:",
                        choices = c("Ladder plot"          = "bar",
                                    "Overlay on network"    = "overlay")),
            tags$b("Node ordering:"),
            selectInput(ns("pred_sort_by"), "Sort by:",
                        choices = c("R² value"               = "value",
                                    "Alphabetical"            = "alpha",
                                    "Original variable order" = "original"),
                        selected = "value"),
            radioButtons(ns("pred_sort_dir"), NULL,
                         choices  = c("Highest at top ↑" = "asc",
                                      "Lowest at top ↓"  = "desc"),
                         selected = "asc", inline = TRUE),
            tags$hr(),
            sliderInput(ns("pred_point_size"), "Point size:", 0.5, 5, 2, 0.5),
            sliderInput(ns("pred_line_width"), "Line width:", 0.2, 2.0, 0.7, 0.1),
            sliderInput(ns("pred_text_size"),  "Text size:", 6, 18, 11, 1),
            colourInput(ns("pred_line_colour"), "Line colour:", value = "#3498db"),
            tags$hr(),
            actionButton(ns("run_pred"), "Compute Predictability",
                         class = "btn-primary w-100", icon = icon("play"))
          ),
          div(
            uiOutput(ns("pred_summary")),
            conditionalPanel(
              condition = paste0("input['", ns("pred_type"), "'] == 'overlay'"),
              div(class = "alert alert-info small p-2 mb-2",
                  bsicons::bs_icon("info-circle"),
                  " ", tags$b("Overlay on network:"),
                  " R² values are stored and used in Visualise to size nodes
                    proportionally (select ‘Size nodes by: Predictability R²’).
                    High R² nodes are strongly predicted by their neighbours.")
            ),
            plotOutput(ns("pred_plot"), height = "600px"),
            div(
              class = "mt-2 d-flex gap-2",
              downloadButton(ns("dl_pred_png"), "PNG", class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_pred_csv"), "CSV", class = "btn-sm btn-outline-secondary")
            ),
            uiOutput(ns("pred_interpret"))
          )
        )
      )
    })

    pred_result <- reactiveVal(NULL)

    observeEvent(input$run_pred, {
      req(rv$analysis_data %||% rv$data)
      df <- rv$analysis_data %||% rv$data
      df <- df[, sapply(df, is.numeric), drop = FALSE]

      # mgm rejects Inf, -Inf, and NaN.
      # is.infinite() does NOT catch NaN — use !is.finite() which catches all three.
      df[] <- lapply(df, function(x) { x[!is.finite(x)] <- NA_real_; x })
      # Drop rows that are entirely NA
      df <- df[rowSums(!is.na(df)) > 0, , drop = FALSE]
      # Remove zero-variance columns (SD = 0 triggers Inf in mgm's internal standardisation)
      sd_ok <- sapply(df, function(x) { s <- sd(x, na.rm = TRUE); !is.na(s) && s > 0 })
      if (!all(sd_ok)) {
        dropped <- paste(names(df)[!sd_ok], collapse = ", ")
        showNotification(paste("Removed zero-variance column(s):", dropped), type = "warning")
        df <- df[, sd_ok, drop = FALSE]
      }

      withProgress(message = "Computing predictability…", {
        tryCatch({
          # When Step 3 already fitted an MGM, reuse that exact fit (same k,
          # rule, criterion, type/level vectors) instead of quietly re-fitting
          # a fresh k = 2 MGM that may disagree with the displayed network.
          # rv$network_object is a bootnetResult in that case; its $results
          # slot holds the underlying mgm fit and $data the (listwise) matrix.
          reuse_mgm <- isTRUE((rv$network_method %||% "") == "mgm") &&
            inherits(rv$network_object, "bootnetResult") &&
            !is.null(rv$network_object$results)

          if (reuse_mgm) {
            fit      <- rv$network_object$results
            pred_mat <- as.matrix(rv$network_object$data %||% df)
          } else {
            tl <- mgm_type_level(df, rv$var_manifest)
            fit <- mgm::mgm(data = as.matrix(df), type = tl$type, level = tl$level,
                            k = 2, verbatim = FALSE)
            pred_mat <- as.matrix(df)
          }

          # predict.mgm is the documented S3 method; the mgm::: fallback is a
          # safety net for older mgm builds where dispatch on the fit class
          # is not registered.
          pred <- tryCatch(
            predict(fit, data = pred_mat),
            error = function(e) mgm:::predict.mgm(fit, data = pred_mat)
          )

          # Extract R2 robustly (column name varies across mgm versions)
          err <- pred$errors
          r2_col <- intersect(c("R2", "R2.1", "Accuracy", "accuracy"), colnames(err))[1]
          r2 <- if (!is.na(r2_col)) err[, r2_col] else rep(NA_real_, ncol(pred_mat))
          # For binary nodes, Accuracy is returned instead of R2
          acc_col <- intersect(c("Accuracy", "accuracy"), colnames(err))[1]
          if (!is.na(acc_col) && all(is.na(r2))) r2 <- err[, acc_col]
          names(r2) <- colnames(pred_mat)

          rv$r2_values             <- r2
          rv$predictability_est_id <- rv$estimation_id %||% 0L
          pred_result(r2)
          showNotification("Predictability computed.", type = "message")
        }, error = function(e) {
          showNotification(paste("Predictability error:", e$message), type = "error", duration = NULL)
        })
      })
    })

    output$pred_summary <- renderUI({
      r2 <- pred_result()
      if (is.null(r2)) return(if (!is.null(rv$network_object)) skeleton_card(3, 28) else NULL)
      lbl <- relabel_named_vector(r2, node_label_map(rv))
      layout_columns(
        col_widths = c(4, 4, 4),
        value_box("Mean R²",    round(mean(lbl, na.rm = TRUE), 3), theme = "info"),
        value_box("Highest R²", paste0(names(which.max(lbl)), ": ", round(max(lbl, na.rm = TRUE), 3)), theme = "success"),
        value_box("Lowest R²",  paste0(names(which.min(lbl)), ": ", round(min(lbl, na.rm = TRUE), 3)), theme = "secondary")
      )
    })

    output$pred_interpret <- renderUI({
      r2 <- pred_result()
      map <- node_label_map(rv)
      example <- if (!is.null(r2) && length(r2) > 0) {
        lbl <- relabel_named_vector(r2, map)
        sprintf("Mean node predictability was %.2f, meaning that on average %.0f%% of the variance of each node was explained by its neighbouring nodes. Predictability was highest for %s (%.2f) and lowest for %s (%.2f).",
                mean(lbl, na.rm = TRUE), 100 * mean(lbl, na.rm = TRUE),
                names(which.max(lbl)), max(lbl, na.rm = TRUE), names(which.min(lbl)), min(lbl, na.rm = TRUE))
      } else NULL
      interpret_note(
        interpret = list(
          tags$p("For each node, R\u00b2 is the proportion of its variance explained by all the nodes it is connected to. R\u00b2 = 0.30 means its neighbours account for 30% of its variation; the rest is due to factors outside the network (measurement error, unmeasured causes). ",
                 "It shows how self-contained or externally driven each node is, and how much the network could in principle influence it (Haslbeck & Fried, 2017)."),
          tags$p("Report it as a companion to centrality, not a replacement. It is an in-sample statistic, so it says nothing about causal direction and should not be compared across studies with different variables or estimation methods. For binary or categorical nodes the accuracy-based measure is shown instead of R\u00b2 (Haslbeck & Waldorp, 2018).")
        ),
        report = if (!is.null(example)) tagList(example, tags$div(class = "small text-muted mt-1", "(Filled in from your results; edit before use.)")) else
          "Mean node predictability was 0.26, meaning that on average 26% of the variance of each node was explained by its neighbours (cf. McNally et al., 2017); predictability was highest for node A (0.36).",
        ref_keys = c("haslbeck_predictability", "haslbeck_pred_method", "mcnally_ocd_depression_bayesian")
      )
    })

    draw_pred_plot <- function() {
      r2 <- pred_result()
      req(r2)
      map <- node_label_map(rv)
      build_predictability_ladder(
        relabel_named_vector(r2, map),
        text_size   = input$pred_text_size  %||% 11,
        point_size  = input$pred_point_size %||% 2,
        line_width  = input$pred_line_width %||% 0.7,
        line_colour = input$pred_line_colour %||% "#3498db",
        sort_by     = input$pred_sort_by  %||% "value",
        sort_dir    = input$pred_sort_dir %||% "asc",
        node_order  = if (is.null(map)) rv$node_names else unname(map)
      )
    }

    output$pred_plot <- renderPlot(draw_pred_plot())

    # Mirrors current display settings into rv so mod_reporting.R's figure
    # bundle matches the live plot instead of a separately hardcoded look
    # (same reasoning as the equivalent observers in mod_centrality.R /
    # mod_bridge.R).
    observe({
      rv$predictability_display_settings <- list(
        text_size   = input$pred_text_size  %||% 11,
        point_size  = input$pred_point_size %||% 2,
        line_width  = input$pred_line_width %||% 0.7,
        line_colour = input$pred_line_colour %||% "#3498db",
        sort_by     = input$pred_sort_by  %||% "value",
        sort_dir    = input$pred_sort_dir %||% "asc"
      )
    })

    # Restores every sidebar control above from a loaded project/autosave —
    # same reasoning as mod_centrality.R's identical observer.
    observeEvent(rv$ui_restore_token, {
      vals <- rv$predictability_display_settings
      req(vals)
      # Widget ids carry a "pred_" prefix that the mirrored field names
      # above don't — restore_ui_state() matches values/spec by name, so
      # build a values list keyed by the real widget ids.
      restore_ui_state(session, ns, list(
        pred_text_size   = vals$text_size,
        pred_point_size  = vals$point_size,
        pred_line_width  = vals$line_width,
        pred_line_colour = vals$line_colour,
        pred_sort_by     = vals$sort_by,
        pred_sort_dir    = vals$sort_dir
      ), list(
        pred_text_size   = "slider",
        pred_point_size  = "slider",
        pred_line_width  = "slider",
        pred_line_colour = "colour",
        pred_sort_by     = "select",
        pred_sort_dir    = "radio"
      ))
    }, ignoreInit = TRUE)

    output$dl_pred_png <- downloadHandler(
      filename = function() fig_filename(rv, "predictability", "Predictability_R2", "png"),
      content  = function(file) {
        r2 <- pred_result(); req(r2)
        grDevices::png(file, width = 8, height = max(5, length(r2) * 0.25 + 1.5),
                       units = "in", res = 300)
        print(draw_pred_plot())
        grDevices::dev.off()
      }
    )
    output$dl_pred_csv <- downloadHandler(
      filename = function() table_filename(rv, "predictability", "Predictability_R2", "csv"),
      content  = function(file) {
        r2 <- pred_result()
        write.csv(data.frame(Label = relabel_nodes(names(r2), node_label_map(rv)), Variable = names(r2), R2 = round(r2, 4)),
                  file, row.names = FALSE)
      }
    )
  })
}

