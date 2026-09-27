
  # Remember which pages the user has actually opened (while they were unlocked):
  # pages that are views rather than stored results turn green once reviewed.
  observeEvent(active_page(), {
    pg <- active_page()
    st <- isolate(status())
    if (!is.null(st[pg]) && !is.na(st[pg]) && st[[pg]] != "locked" &&
        !(pg %in% (isolate(rv$visited) %||% character(0)))) {
      rv$visited <- c(isolate(rv$visited) %||% character(0), pg)
    }
  }, ignoreInit = TRUE)

  # ── Context bar: what is loaded / estimated / trustworthy ──────────────────
  output$context_bar <- renderUI({
    st <- status()

    data_chip <- if (is.null(rv$data)) {
      tags$span(class = "cl-chip cl-chip-empty", bsicons::bs_icon("database"), "No data — import to begin")
    } else {
      n_inc <- if (!is.null(rv$var_manifest))
        sum(vapply(rv$var_manifest, function(v) isTRUE(v$include), logical(1))) else NA
      tags$span(class = "cl-chip", title = "Loaded dataset (rows × columns; variables included in the network)",
                bsicons::bs_icon("database"),
                tags$b(rv$data_name %||% "data"),
                sprintf("%s × %s", format(nrow(rv$data), big.mark = ","), ncol(rv$data)),
                if (!is.na(n_inc)) sprintf("· %d included", n_inc))
    }

    net_chip <- if (is.null(rv$network_object)) {
      tags$span(class = "cl-chip cl-chip-empty", bsicons::bs_icon("diagram-3"), "No network yet")
    } else {
      wm <- rv$weight_matrix
      p  <- if (!is.null(wm)) ncol(wm) else NA
      e  <- if (!is.null(wm)) sum(wm[upper.tri(wm)] != 0, na.rm = TRUE) else NA
      method_lbl <- switch(rv$network_method %||% "", ebicglasso = "EBICglasso", pcor = "Partial corr.",
                           ising = "Ising", mgm = "MGM", cor = "Correlation", bggm = "Bayesian GGM",
                           rv$network_method %||% "network")
      tags$span(class = "cl-chip cl-chip-ok", title = "Current network",
                bsicons::bs_icon("diagram-3"), tags$b(method_lbl),
                if (!is.na(p)) sprintf("%d nodes · %d edges", p, e))
    }

    cs_chip <- if (!is.null(rv$cs_coefficients)) {
      cs <- rv$cs_coefficients
      val <- suppressWarnings(as.numeric(unlist(cs[["strength"]] %||% cs[["Strength"]] %||% cs[[1]]))[1])
      if (!is.na(val)) {
        cls <- if (val >= 0.5) "cl-chip-ok" else if (val >= 0.25) "cl-chip-warn" else "cl-chip-bad"
        tags$span(class = paste("cl-chip", cls),
                  title = "Correlation-stability coefficient for strength. ≥0.25 is the minimum for interpreting centrality; ≥0.5 is good.",
                  bsicons::bs_icon("shield-check"), sprintf("CS = %.2f", val))
      }
    }

    stale_names <- names(st)[st == "stale"]
    stale_chip <- if (length(stale_names) > 0) {
      tags$span(class = "cl-chip cl-chip-warn",
                title = paste("Re-run:", paste(NAV_ITEMS[stale_names] |> vapply(`[[`, "", "label"), collapse = ", ")),
                bsicons::bs_icon("exclamation-triangle"), sprintf("%d result(s) out of date", length(stale_names)))
    }

    tagList(data_chip, net_chip, cs_chip, stale_chip)
  })

  # ── Unsaved-changes tracking ───────────────────────────────────────────────
  state_sig <- reactive({
    paste(rv$data_name, rv$estimation_id, !is.null(rv$centrality_df), !is.null(rv$community_membership),
          !is.null(rv$bridge_result), !is.null(rv$r2_values), !is.null(rv$boot_accuracy),
          !is.null(rv$cs_coefficients), !is.null(rv$dag_object), length(rv$batch_networks),
          length(rv$decision_log), length(rv$variable_presets), sep = "|")
  })

  output$topbar_actions <- renderUI({
    tagList(
      if (!is.null(rv$data))
        tags$button(type = "button", class = "btn btn-primary btn-sm",
                    onclick = "Shiny.setInputValue('pipeline_open', Math.random(), {priority:'event'})",
                    `data-cl-tip-text` = "Run estimation, centrality, communities, bridge and predictability in one go.",
                    bsicons::bs_icon("play-fill"), tags$span(class = "cl-btn-text", " Run standard analysis")),
      if (!is.null(rv$data))
        tags$button(type = "button",
                    class = paste("btn btn-sm", if (is_dirty()) "btn-outline-primary" else "btn-outline-secondary"),
                    onclick = "Shiny.setInputValue('quick_save', Math.random(), {priority:'event'})",
                    `data-cl-tip-text` = "Saves the WHOLE PROJECT (data, settings and every result) so you can reopen it later (Ctrl/Cmd + S). Variable setup on the Import page is applied automatically and does not need this button.",
                    bsicons::bs_icon(if (is_dirty()) "floppy" else "check2"),
                    tags$span(class = "cl-btn-text", if (is_dirty()) " Save project" else " Project saved"))
    )
  })

  # ── Auto-save (private per browser; ISO 9241-110 robustness) ──────────────
  # Keyed by a random per-browser id (localStorage) so that, on a shared
  # server, one user's autosave can never be offered to another user.
  autosave_path <- reactive({
    req(input$client_id)
    id <- gsub("[^A-Za-z0-9-]", "", input$client_id)
    file.path(project_store_dir(), paste0("autosave_", substr(id, 1, 60), ".rds"))
  })
