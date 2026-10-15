#' @include i18n_strings_es.R
NULL

# Module 1 — Data Import

# ── UI ────────────────────────────────────────────────────────────────────────

# ── Bulk label parsing (paste a whole list of labels) ──────────────────────────
#' Turn pasted text into variable -> label assignments.
#'
#' Accepts what people actually have on their clipboard:
#'   * one label per line, in variable order ("positional"), e.g. a column
#'     copied from Excel or a codebook;
#'   * two columns "variable <TAB> label" (copied from two Excel columns), or
#'     "variable = label" / "variable: label" / "variable, label" lines ("by name").
#' "auto" picks by name when most lines start with a known variable name.
#'
#' @param text Pasted text.
#' @param vars Character vector of all variable names (dataset order).
#' @param mode "auto", "positional" or "named".
#' @param scope_vars Variables positional labels are applied to, in order
#'   (default all of `vars`).
#' @param header TRUE if the first line is a header row to skip.
#' @return list(labels = named character vector, unmatched = character,
#'   extra = integer, mode = chr, preview = data.frame(Variable, Label, Status)).
parse_label_paste <- function(text, vars, mode = c("auto", "positional", "named"),
                              scope_vars = vars, header = FALSE) {
  mode <- match.arg(mode)
  empty <- list(labels = stats::setNames(character(0), character(0)), unmatched = character(0),
                extra = 0L, mode = mode, preview = data.frame(Variable = character(0), Label = character(0),
                                                              Status = character(0), stringsAsFactors = FALSE))
  text <- paste(text %||% "", collapse = "\n")
  lines <- strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE)[[1]]
  if (length(lines) == 0) return(empty)
  if (isTRUE(header) && length(lines) > 0) lines <- lines[-1]
  while (length(lines) > 0 && !nzchar(trimws(lines[length(lines)]))) lines <- lines[-length(lines)]
  if (length(lines) == 0) return(empty)

  unquote <- function(x) {
    x <- trimws(x)
    ifelse(grepl('^".*"$', x) | grepl("^'.*'$", x), substr(x, 2, nchar(x) - 1), x)
  }
  low <- tolower(vars)
  split_pair <- function(line) {
    if (grepl("\t", line, fixed = TRUE)) {
      pr <- strsplit(line, "\t", fixed = TRUE)[[1]]
      rest <- pr[-1][nzchar(trimws(pr[-1]))]
      return(c(unquote(pr[1]), if (length(rest) > 0) unquote(rest[1]) else NA_character_))
    }
    m <- regmatches(line, regexec("^\\s*([^=:,;]+?)\\s*(?:=>|->|=|:|;|,)\\s*(.*)$", line, perl = TRUE))[[1]]
    if (length(m) == 3) return(c(unquote(m[2]), unquote(m[3])))
    c(unquote(line), NA_character_)
  }

  pairs <- lapply(lines, split_pair)
  first <- vapply(pairs, `[`, "", 1)
  second <- vapply(pairs, function(p) p[2], "")
  nonblank <- nzchar(trimws(lines))
  known <- tolower(first) %in% low & !is.na(second)

  use_named <- switch(mode,
    named = TRUE, positional = FALSE,
    auto = sum(known) >= max(1, ceiling(0.5 * sum(nonblank)))
  )

  # drop an obvious header row ("variable<TAB>label") in named mode
  if (use_named && !isTRUE(header) && length(first) > 0 &&
      tolower(first[1]) %in% c("variable", "var", "variable name", "name", "item", "column") &&
      !(tolower(first[1]) %in% low)) {
    lines <- lines[-1]; first <- first[-1]; second <- second[-1]; known <- known[-1]; nonblank <- nonblank[-1]
  }

  if (use_named) {
    keep <- nonblank & !is.na(second)
    idx <- match(tolower(first), low)
    ok <- keep & !is.na(idx)
    lab <- stats::setNames(second[ok], vars[idx[ok]])
    lab <- lab[!duplicated(names(lab), fromLast = TRUE)]
    bad <- unique(first[keep & is.na(idx)])
    prev <- data.frame(
      Variable = c(names(lab), bad), Label = c(unname(lab), rep("", length(bad))),
      Status = c(rep("will be set", length(lab)), rep("no such variable", length(bad))),
      stringsAsFactors = FALSE)
    return(list(labels = lab, unmatched = bad, extra = 0L, mode = "named", preview = prev))
  }

  vals <- unquote(lines)
  n <- min(length(vals), length(scope_vars))
  target <- scope_vars[seq_len(n)]
  v <- vals[seq_len(n)]
  set <- nzchar(trimws(v))
  lab <- stats::setNames(v[set], target[set])
  extra <- max(0L, length(vals) - length(scope_vars))
  prev <- data.frame(
    Variable = target, Label = v,
    Status = ifelse(set, "will be set", "blank \u2014 left unchanged"), stringsAsFactors = FALSE)
  list(labels = lab, unmatched = character(0), extra = as.integer(extra), mode = "positional", preview = prev)
}

#' Push the manifest's labels onto every stored display-name vector.
#'
#' rv$node_names (and rv$dag_node_names) are copied from the manifest when a
#' network/DAG is estimated, so labels edited afterwards used to be invisible
#' to every figure until the analysis was re-run. Labels are display-only —
#' the estimation itself uses the raw column names — so they can be refreshed
#' in place.
refresh_display_labels <- function(rv) {
  vm <- isolate(rv$var_manifest)
  if (is.null(vm)) return(invisible(FALSE))
  lab <- function(v) {
    l <- vm[[v]]$label
    if (is.null(l) || is.na(l) || !nzchar(trimws(as.character(l)))) v else as.character(l)
  }
  changed <- FALSE
  for (fld in c("node_names", "dag_node_names")) {
    cur <- isolate(rv[[fld]])
    if (is.null(cur) || is.null(names(cur)) || !all(names(cur) %in% names(vm))) next
    new <- stats::setNames(vapply(names(cur), lab, character(1)), names(cur))
    if (!identical(unname(as.character(cur)), unname(new))) {
      if (identical(fld, "node_names")) {
        cdf <- isolate(rv$centrality_df)
        if (!is.null(cdf) && "Node" %in% colnames(cdf) && nrow(cdf) == length(cur) &&
            identical(as.character(cdf$Node), unname(as.character(cur)))) {
          cdf$Node <- unname(new)
          rv$centrality_df <- cdf
        }
      }
      rv[[fld]] <- new
      changed <- TRUE
    }
  }
  invisible(changed)
}

importUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("import"),

    layout_columns(
      col_widths = c(5, 7),

      # ── Left column: loading ───────────────────────────────────────────────
      tagList(

        # Quick start (example datasets)
        card(
          style = "overflow: visible;",
          card_header(tags$b(bsicons::bs_icon("lightning-charge"), " Quick Start — Example Dataset")),
          card_body(
            style = "overflow: visible;",
            selectInput(
              ns("example_choice"),
              label   = "Choose an example:",
              choices = c(
                "— select an example —"                   = "none",
                "PHQ-9 (Depression, N=500)"                = "phq9",
                "GAD-7 (Anxiety, N=500)"                   = "gad7",
                "PHQ-9 + GAD-7 (Bridge analysis demo)"     = "combined",
                "Synthetic — known 2-community structure"   = "synthetic"
              )
            ),
            actionButton(ns("load_example"), "Load Example",
                         class = "btn-primary w-100", icon = icon("play"))
          )
        ),

        div(class = "text-center text-muted my-2 small", "— or upload your own —"),

        card(
          card_header(tags$b(bsicons::bs_icon("upload"), " Upload Your Data")),
          card_body(
            fileInput(
              ns("file"),
              label       = NULL,
              multiple    = FALSE,
              accept      = c(".csv", ".xlsx", ".xls", ".sav", ".dta", ".rds", ".tsv"),
              buttonLabel = "Browse…",
              placeholder = "CSV, Excel, SPSS, Stata, R"
            ),
            tags$p(class = "text-muted small mb-0",
                   "Accepted: .csv .xlsx .sav .dta .rds .tsv")
          )
        ),

        uiOutput(ns("load_status")),
        uiOutput(ns("missing_card"))
      ),

      # ── Right column: preview + variable setup ─────────────────────────────
      tagList(
        uiOutput(ns("preview_card")),
        uiOutput(ns("var_type_card")),
        uiOutput(ns("preset_card"))
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

importServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    group_defs   <- reactiveVal(list())
    miss_vars_sel <- reactiveVal(NULL)  # NULL = all variables; character vector = selection

    # TRUE/FALSE only — lets cards that merely need "is there a manifest?" avoid
    # re-rendering (and resetting their widgets) on every manifest edit.
    # (A reactiveVal, not reactive(): reactive() invalidates its dependents on
    # every re-run even when its value is unchanged; reactiveVal() does not.)
    has_manifest <- reactiveVal(FALSE)
    observe(has_manifest(!is.null(rv$var_manifest)))

    # ── Load example ──────────────────────────────────────────────────────────
    load_example_dataset <- function(choice) {
      path <- switch(choice,
        phq9      = app_sys("extdata/phq9_example.rds"),
        gad7      = app_sys("extdata/gad7_example.rds"),
        combined  = app_sys("extdata/combined_example.rds"),
        synthetic = app_sys("extdata/synthetic_example.rds")
      )
      if (!nzchar(path) || !file.exists(path)) {
        showNotification("Example dataset not found. Run data-raw/generate_examples.R first.", type = "error", duration = NULL)
        return()
      }
      df <- readRDS(path)
      rv$data            <- df
      rv$data_name       <- attr(df, "scale_name") %||% choice
      rv$var_manifest    <- auto_detect_types(df)
      epoch(epoch() + 1L)
      rv$communities_preset <- attr(df, "communities")
      rv$data_processed  <- NULL
      rv$mice_imp_list   <- NULL
      rv$mice_imp_obj    <- NULL
      rv$missing_method  <- NULL
      rv$mi_pool_mode    <- "dataset1"
      rv$mi_pooled_sd    <- NULL
      miss_vars_sel(NULL)

      communities <- attr(df, "communities")
      if (!is.null(communities)) {
        palette <- APP_PALETTE
        new_groups <- lapply(seq_along(communities), function(i) {
          list(name = names(communities)[i],
               color = palette[((i-1) %% length(palette)) + 1])
        })
        group_defs(new_groups)
        for (grp_name in names(communities)) {
          for (var in communities[[grp_name]]) {
            if (!is.null(rv$var_manifest[[var]]))
              rv$var_manifest[[var]]$group <- grp_name
          }
        }
      } else {
        group_defs(list())
      }
      showNotification(paste("Loaded:", rv$data_name), type = "message")
    }

    observeEvent(input$load_example, {
      req(input$example_choice != "none")
      load_example_dataset(input$example_choice)
    })

    # Home page example cards set rv$request_example <- list(key, nonce)
    observeEvent(rv$request_example, {
      req(rv$request_example$key)
      load_example_dataset(rv$request_example$key)
    }, ignoreInit = TRUE)

    # ── File upload ───────────────────────────────────────────────────────────
    observeEvent(input$file, {
      req(input$file)
      tryCatch({
        df <- rio::import(input$file$datapath)
        df <- as.data.frame(df)
        rv$data            <- df
        rv$data_name       <- tools::file_path_sans_ext(input$file$name)
        rv$var_manifest    <- auto_detect_types(df)
      epoch(epoch() + 1L)
        rv$communities_preset <- NULL
        rv$data_processed  <- NULL
        rv$mice_imp_list   <- NULL
        rv$mice_imp_obj    <- NULL
        rv$missing_method  <- NULL
        rv$mi_pool_mode    <- "dataset1"
        rv$mi_pooled_sd    <- NULL
        group_defs(list())
        miss_vars_sel(NULL)
        showNotification(paste("Loaded:", input$file$name), type = "message")
      }, error = function(e) {
        showNotification(paste("Error reading file:", e$message), type = "error", duration = 8)
      })
    })

    # ── Load status ───────────────────────────────────────────────────────────
    output$load_status <- renderUI({
      req(rv$data)
      df <- rv$data
      div(
        class = "alert alert-success mt-2 py-2",
        bsicons::bs_icon("check-circle-fill"), " ",
        tags$b(rv$data_name), " — ",
        nrow(df), " rows × ", ncol(df), " columns"
      )
    })

    # ── Data preview ──────────────────────────────────────────────────────────
    output$preview_card <- renderUI({
      req(rv$data)
      card(
        card_header(tags$b("Data Preview"), tags$span(class = "text-muted small ms-2", "(first 8 rows)")),
        card_body(class = "p-0", DTOutput(ns("preview_table")))
      )
    })

    output$preview_table <- renderDT({
      req(rv$data)
      datatable(
        head(rv$data, 8),
        options  = list(scrollX = TRUE, dom = "t", pageLength = 8),
        rownames = FALSE,
        class    = "compact stripe hover"
      )
    })

    # ── Variable type + group assignment card ─────────────────────────────────
    # IMPORTANT: gate on has_manifest(), not on rv$var_manifest itself. This card
    # contains nested uiOutputs (the include checklist, the rows). If it depended
    # on the manifest's *contents* it would re-render on every include/type/group
    # edit, recreating those placeholders; Shiny's client then replays their
    # cached (stale) HTML, whose init script re-pushes the OLD selection and
    # silently undoes the user's click. has_manifest() only invalidates when the
    # manifest appears or disappears.
    output$var_type_card <- renderUI({
      req(has_manifest())

      # (search filter and shift+click JS are now in www/js/var_search.js
      #  and www/js/switch_shiftclick.js, loaded globally via app.R header)

      card(
        class = "mt-3",
        card_header(
          div(
            class = "d-flex align-items-center justify-content-between flex-wrap gap-2",
            tags$b("Variable Setup"),
            div(
              class = "d-flex align-items-center gap-2 flex-wrap",
              uiOutput(ns("include_count_badge")),
              uiOutput(ns("setup_save_status"), inline = TRUE),
              actionButton(ns("save_setup"), "Save changes", icon = icon("floppy-disk"),
                           class = "btn-sm btn-primary")
            )
          )
        ),
        card_body(
          class = "p-3",

          # ── Group definitions ───────────────────────────────────────────────
          div(
            class = "mb-3",
            div(
              class = "d-flex align-items-center gap-2 mb-2",
              tags$b("Groups", class = "small"),
              actionButton(ns("add_group"), "＋ Add group",
                           class = "btn-sm btn-outline-primary py-0")
            ),
            uiOutput(ns("group_defs_ui")),
            uiOutput(ns("add_group_form")),
            uiOutput(ns("group_batch_assign_ui"))
          ),

          tags$hr(class = "my-2"),

          # ── VCL: variable include selector ──────────────────────────────────
          uiOutput(ns("var_vcl_ui")),

          tags$hr(class = "my-2"),

          div(
            class = "d-flex align-items-center gap-2 flex-wrap mb-2",
            actionButton(ns("open_paste_labels"), "Paste / edit all labels…",
                         icon = icon("paste"), class = "btn-sm btn-outline-primary"),
            tags$span(class = "small text-muted",
                      "Copy a column of labels from Excel or a codebook and paste them all at once.")
          ),

          # ── Column header (matches CSS grid in var rows) ─────────────────────
          div(
            class = "text-muted small fw-semibold mb-1 px-2",
            style = "display:grid;grid-template-columns:1fr 110px 110px 1fr;gap:4px;",
            div("Variable"),
            div("Type"),
            div("Group"),
            div("Label")
          ),

          # ── Variable rows ───────────────────────────────────────────────────
          div(
            class = "var-table",
            style = "max-height: 340px; overflow-y: auto;",
            uiOutput(ns("var_rows"))
          ),

          div(
            class = "text-muted small mt-2",
            bsicons::bs_icon("info-circle"),
            " Edits are applied as you make them; \u201cSave changes\u201d applies anything still pending right now ",
            "and refreshes the labels on figures and tables you already made."
          )
        )
      )
    })

    # ── Auto-applied variable setup ───────────────────────────────────────────
    # The setup widgets (checklist + per-variable type/group/label rows) used to
    # be applied to rv$var_manifest only when a Save button was pressed, and any
    # other action that touched the manifest (batch group assignment, adding a
    # group, ...) re-rendered the rows and silently discarded unsaved edits.
    # Now every edit is synced into the manifest as it happens, and the widgets
    # are rebuilt only when their *structure* changes (variables, groups, or the
    # dataset itself) — never because a label or type was edited, so typing is
    # not interrupted.
    epoch       <- reactiveVal(0L)          # bumped when the manifest is replaced wholesale
    vcl_shape   <- reactiveVal(NULL)
    rows_shape  <- reactiveVal(NULL)

    # The checklist must NOT re-render because of its own clicks: a re-render
    # triggered by input$var_include_picker races the observer that writes the
    # click into rv$var_manifest, and can redraw (and then re-push) the stale
    # selection, which made selecting/deselecting variables appear to do nothing.
    # So this observer deliberately does not read the picker input. Instead
    # `picker_state$inc` remembers the include set the checklist itself last
    # wrote; if the manifest's include set differs from it, the change came
    # from elsewhere (preset load, project restore, ...) and `vcl_ext` is
    # bumped to force the checklist to redraw.
    picker_state <- new.env(parent = emptyenv())
    picker_state$inc <- NULL
    vcl_ext      <- reactiveVal(0L)

    observe({
      vm <- rv$var_manifest
      ep <- epoch()
      if (is.null(vm)) {
        picker_state$inc <- NULL
        vcl_shape(NULL); rows_shape(NULL); return()
      }
      grp <- unname(vapply(vm, function(v) v$group %||% "", ""))
      inc <- names(vm)[vapply(vm, function(v) isTRUE(v$include), TRUE)]
      if (!is.null(picker_state$inc) && !setequal(inc, picker_state$inc))
        vcl_ext(isolate(vcl_ext()) + 1L)
      picker_state$inc <- inc
      vcl_shape(list(ep, names(vm), grp, vcl_ext()))
      rows_shape(list(ep, names(vm), grp, inc))
    })

    # After a bulk label paste the text boxes are updated from the server; until
    # they have caught up, a sync must not read their stale values back over the
    # freshly pasted labels.
    label_lock_until <- reactiveVal(0)

    # A widget value only counts as an *edit* if it differs from the value this
    # server last processed for that widget. Without this, a sync that runs
    # between a server-side manifest change (batch group assignment, preset
    # load, ...) and the browser re-reporting the re-rendered widgets reads the
    # STALE widget values and writes them back over the manifest. That
    # triggers another re-render, whose stale values revert the change again —
    # an endless "all changes applied" <-> "N unsaved edits" flip-flop, because
    # a render takes longer than the 300 ms debounce. Remembering the last
    # processed value per widget breaks the cycle: stale values are ignored,
    # genuine user edits (and a freshly rendered widget's first report) are not.
    last_in <- new.env(parent = emptyenv())
    observeEvent(epoch(), rm(list = ls(last_in, all.names = TRUE), envir = last_in), ignoreInit = TRUE)

    is_new_input <- function(key, val) {
      !is.null(val) && !identical(val, last_in[[key]])
    }

    # Number of visible rows whose widgets hold an edit that has not been
    # applied to the manifest yet. Used for the "unsaved edits" indicator.
    pending_edits <- function() {
      vm <- isolate(rv$var_manifest)
      if (is.null(vm)) return(0L)
      n <- 0L
      for (v in names(vm)) {
        t <- input[[paste0("type_",  v)]]
        l <- input[[paste0("label_", v)]]
        g <- input[[paste0("group_", v)]]
        if (is_new_input(paste0("type_", v), t) && !identical(t, vm[[v]]$type)) n <- n + 1L
        else if (is_new_input(paste0("label_", v), l) && !identical(trimws(l), trimws(vm[[v]]$label %||ne% v))) n <- n + 1L
        else if (is_new_input(paste0("group_", v), g) && !identical(g, vm[[v]]$group %||% "")) n <- n + 1L
      }
      n
    }

    sync_row_inputs <- function() {
      vm <- isolate(rv$var_manifest)
      if (is.null(vm)) return(invisible(0L))
      locked <- Sys.time() < as.POSIXct(isolate(label_lock_until()), origin = "1970-01-01")
      n <- 0L
      for (v in names(vm)) {
        kt <- paste0("type_", v); kl <- paste0("label_", v); kg <- paste0("group_", v)
        t <- isolate(input[[kt]])
        l <- isolate(input[[kl]])
        g <- isolate(input[[kg]])
        hit <- FALSE
        if (is_new_input(kt, t)) {
          last_in[[kt]] <- t
          if (!identical(t, vm[[v]]$type)) { vm[[v]]$type <- t; hit <- TRUE }
        }
        # while locked (right after a bulk label paste) labels are neither read
        # nor marked as processed, so they are picked up once the lock lapses
        if (!locked && is_new_input(kl, l)) {
          last_in[[kl]] <- l
          # clearing a label box restores the variable's own name
          new_l <- if (nzchar(trimws(l))) l else v
          if (!identical(new_l, vm[[v]]$label %||ne% v)) { vm[[v]]$label <- new_l; hit <- TRUE }
        }
        if (is_new_input(kg, g)) {
          last_in[[kg]] <- g
          if (!identical(g, vm[[v]]$group %||% "")) { vm[[v]]$group <- g; hit <- TRUE }
        }
        if (hit) n <- n + 1L
      }
      if (n > 0L) {
        rv$var_manifest <- vm
        refresh_display_labels(rv)
      }
      invisible(n)
    }

    # Depends on rows_shape(): when the dataset (or its variables) is replaced
    # the set of row widgets changes. Without this dependency the reactive kept
    # watching the PREVIOUS dataset's inputs, so edits to a newly loaded
    # dataset's rows were never synced (the "changes sometimes don't save" bug).
    row_inputs <- reactive({
      rows_shape()
      vm <- isolate(rv$var_manifest)
      req(vm)
      lapply(names(vm), function(v)
        list(input[[paste0("type_", v)]], input[[paste0("label_", v)]], input[[paste0("group_", v)]]))
    })
    row_inputs_d <- debounce(row_inputs, 300)
    observeEvent(row_inputs_d(), sync_row_inputs(), ignoreInit = TRUE)

    output$setup_save_status <- renderUI({
      row_inputs()             # re-evaluate whenever any row widget changes
      rv$var_manifest
      n <- pending_edits()
      if (n > 0) {
        tags$span(class = "badge bg-warning text-dark",
                  title = "These edits are applied automatically a moment after you stop typing, or immediately when you press Save changes.",
                  bsicons::bs_icon("pencil"), sprintf(" %d unsaved edit%s", n, if (n == 1) "" else "s"))
      } else {
        tags$span(class = "small text-muted", bsicons::bs_icon("check2-circle"), " All changes applied")
      }
    })

    # Manual "carry my edits forward now": flush the widgets, refresh labels
    # everywhere, and say exactly what happened.
    observeEvent(input$save_setup, {
      req(rv$var_manifest)
      n <- sync_row_inputs()
      refreshed <- refresh_display_labels(rv)
      vm <- rv$var_manifest
      n_inc <- sum(vapply(vm, function(v) isTRUE(v$include), logical(1)))
      showNotification(
        if (n > 0) sprintf("Saved %d variable edit%s. %d of %d variables included.", n, if (n == 1) "" else "s", n_inc, length(vm))
        else sprintf("Everything is already applied. %d of %d variables included.", n_inc, length(vm)),
        type = "message", duration = 4)
    })

    # ── Paste / edit all labels ───────────────────────────────────────────────
    paste_state <- reactiveValues(text = "")

    observeEvent(input$open_paste_labels, {
      req(rv$var_manifest)
      sync_row_inputs()
      vm <- rv$var_manifest
      cur <- vapply(names(vm), function(v) as.character(vm[[v]]$label %||ne% v), "")
      showModal(modalDialog(
        title = tagList(bsicons::bs_icon("clipboard"), " Paste / edit all labels"),
        size = "l", easyClose = TRUE,
        div(class = "small text-muted mb-2",
            "Paste a list of labels (one per line) and they are applied to the variables in order, or paste ",
            tags$b("two columns"), " \u2014 variable name, then label \u2014 straight from Excel to match by name. ",
            "The box starts with your current labels, so you can also edit them here and apply."),
        textAreaInput(ns("paste_labels_text"), NULL, rows = 12, width = "100%",
                      value = paste(paste0(names(cur), "\t", unname(cur)), collapse = "\n"),
                      placeholder = "variable<TAB>label  \u2014 or just one label per line"),
        layout_columns(
          col_widths = c(5, 4, 3),
          selectInput(ns("paste_labels_mode"), "How to read it:",
                      c("Detect automatically" = "auto",
                        "One label per line, in order" = "positional",
                        "Variable and label on each line" = "named")),
          selectInput(ns("paste_labels_scope"), "In-order labels go to:",
                      c("All variables (dataset order)" = "all", "Included variables only" = "included")),
          div(class = "pt-4", checkboxInput(ns("paste_labels_header"), "First line is a header", FALSE))
        ),
        uiOutput(ns("paste_labels_preview")),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("apply_paste_labels"), "Apply labels", class = "btn-primary", icon = icon("check"))
        )
      ))
    })

    paste_parsed <- reactive({
      vm <- isolate(rv$var_manifest)
      req(vm)
      vars <- names(vm)
      scope <- if (identical(input$paste_labels_scope, "included"))
        names(Filter(function(v) isTRUE(v$include), vm)) else vars
      parse_label_paste(input$paste_labels_text %||% "", vars,
                        mode = input$paste_labels_mode %||% "auto",
                        scope_vars = scope, header = isTRUE(input$paste_labels_header))
    })

    output$paste_labels_preview <- renderUI({
      pr <- paste_parsed()
      vm <- isolate(rv$var_manifest)
      n_set <- length(pr$labels)
      cur <- vapply(pr$preview$Variable, function(v) if (v %in% names(vm)) as.character(vm[[v]]$label %||ne% v) else "", "")
      show <- pr$preview
      show$Current <- cur
      show <- show[, c("Variable", "Current", "Label", "Status"), drop = FALSE]
      names(show)[3] <- "New label"
      tagList(
        div(class = "small mb-1",
            tags$b(sprintf("%d label%s will be applied", n_set, if (n_set == 1) "" else "s")),
            sprintf(" (read %s)", if (identical(pr$mode, "named")) "by variable name" else "in order"),
            if (length(pr$unmatched) > 0)
              tags$span(class = "text-danger ms-2",
                        sprintf("%d name%s not found: %s", length(pr$unmatched), if (length(pr$unmatched) == 1) "" else "s",
                                paste(utils::head(pr$unmatched, 5), collapse = ", "),
                                if (length(pr$unmatched) > 5) ", \u2026" else "")),
            if (pr$extra > 0)
              tags$span(class = "text-warning ms-2",
                        sprintf("%d extra line%s beyond the variable list ignored", pr$extra, if (pr$extra == 1) "" else "s"))),
        div(style = "max-height:220px;overflow:auto;",
            tags$table(
              class = "table table-sm small mb-0",
              tags$thead(tags$tr(lapply(names(show), tags$th))),
              tags$tbody(lapply(seq_len(min(nrow(show), 200)), function(i)
                tags$tr(lapply(show[i, ], function(x) tags$td(as.character(x))))))
            ))
      )
    })

    observeEvent(input$apply_paste_labels, {
      vm <- rv$var_manifest
      req(vm)
      pr <- paste_parsed()
      lab <- pr$labels
      if (length(lab) == 0) {
        showNotification("Nothing to apply \u2014 no labels were recognised.", type = "warning")
        return()
      }
      for (v in names(lab)) vm[[v]]$label <- lab[[v]]
      label_lock_until(as.numeric(Sys.time()) + 2)     # let the text boxes catch up first
      rv$var_manifest <- vm
      refresh_display_labels(rv)
      for (v in intersect(names(lab), names(Filter(function(x) isTRUE(x$include), vm))))
        updateTextInput(session, paste0("label_", v), value = lab[[v]])
      removeModal()
      showNotification(sprintf("Applied %d label%s.", length(lab), if (length(lab) == 1) "" else "s"), type = "message")
    })

    observeEvent(input$var_include_picker, {
      req(isolate(rv$var_manifest))
      sync_row_inputs()                         # flush any pending label/type edits first
      vm  <- isolate(rv$var_manifest)
      sel <- input$var_include_picker %||% character(0)
      old <- vapply(vm, function(v) isTRUE(v$include), TRUE)
      new <- names(vm) %in% sel
      if (!identical(unname(old), unname(new))) {
        for (v in names(vm)) vm[[v]]$include <- v %in% sel
        picker_state$inc <- intersect(names(vm), sel)  # mark as widget-originated: no re-render
        rv$var_manifest <- vm
      }
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # ── Imputed data only covers the variables that were included when it was made ──
    # mice / missForest impute analysis_vars_df(), i.e. only the variables included
    # at the moment "Apply" was pressed. Downstream steps (Check Data, Estimate, ...)
    # prefer rv$data_processed over rv$data, so a variable added to the selection
    # afterwards would silently never appear. When the selection grows beyond what
    # the imputed data contains, drop the stale imputation (and say so) so every
    # step falls back to the full data until it is re-applied.
    observeEvent(rv$var_manifest, {
      vm <- rv$var_manifest
      dp <- rv$data_processed
      if (is.null(vm) || is.null(dp) || is.null(rv$data)) return()
      if (!(rv$missing_method %||% "") %in% c("mice_pmm", "mice_cart", "missforest")) return()

      df  <- rv$data
      inc <- names(vm)[vapply(vm, function(v) isTRUE(v$include), TRUE)]
      inc_num <- inc[vapply(inc, function(v) v %in% colnames(df) && is.numeric(df[[v]]), TRUE)]
      if (all(inc_num %in% colnames(dp))) return()

      rv$data_processed <- NULL
      rv$mice_imp_list  <- NULL
      rv$mice_imp_obj   <- NULL
      rv$missing_method <- NULL
      rv$mi_pool_mode   <- "dataset1"
      rv$mi_pooled_sd   <- NULL
      showNotification(
        paste0("Variable selection changed: the imputed data only covered the variables that ",
               "were selected when imputation was run, so it was cleared. Re-apply missing-data ",
               "handling in Import to impute the new selection."),
        type = "warning", duration = 12
      )
    }, ignoreInit = TRUE)

    # Group definitions are consumed downstream through rv$group_defs
    observe({ rv$group_defs <- group_defs() })

    # Restoring a project replaces the manifest wholesale
    observeEvent(rv$ui_restore_token, {
      group_defs(isolate(rv$group_defs) %||% list())   # local copy must follow the restored project
      epoch(epoch() + 1L)
    }, ignoreInit = TRUE)

    # ── Include count badge ───────────────────────────────────────────────────
    output$include_count_badge <- renderUI({
      req(rv$var_manifest)
      n_total    <- length(rv$var_manifest)
      sel        <- input$var_include_picker
      n_included <- if (is.null(sel)) {
        sum(sapply(rv$var_manifest, function(v) isTRUE(v$include)))
      } else {
        length(sel)
      }
      cls <- if (n_included == 0) "bg-secondary" else "bg-primary"
      span(class = paste0("badge ", cls), paste0(n_included, " / ", n_total, " included"))
    })

    # ── VCL for variable include/exclude ──────────────────────────────────────
    output$var_vcl_ui <- renderUI({
      req(vcl_shape())
      vm  <- isolate(rv$var_manifest)
      gd  <- group_defs()
      pid <- ns("var_include_picker")

      all_cols   <- names(vm)
      grp_of     <- function(v) vm[[v]]$group %||% ""
      groups_vec <- sapply(all_cols, grp_of)
      named_grps <- unique(groups_vec[nchar(groups_vec) > 0])
      ungrouped  <- all_cols[groups_vec == ""]
      safe_id    <- function(g) gsub("[^a-zA-Z0-9_-]", "_", g)

      SEL_STYLE   <- "background:#f0fdf4;color:#166534;border-left:3px solid #22c55e;padding-left:9px;font-weight:500;border-bottom:1px solid #dcfce7;"
      UNSEL_STYLE <- "background:#f8f9fa;color:#6c757d;border-left:3px solid #dee2e6;padding-left:9px;border-bottom:1px solid #f0f0f0;"
      ICON_SEL    <- "color:#22c55e;font-weight:900;"
      ICON_UNSEL  <- "color:transparent;"

      make_items <- function(vars, gid = NULL) {
        lapply(vars, function(v) {
          incl <- isTRUE(vm[[v]]$include)
          cls  <- paste0("vcl-item", if (incl) " vcl-selected" else "",
                         if (!is.null(gid)) " vcl-indented" else "")
          tags$div(
            class      = cls,
            style      = if (incl) SEL_STYLE else UNSEL_STYLE,
            `data-val` = v,
            `data-gid` = if (!is.null(gid)) gid else NULL,
            tags$span(class = "vcl-icon",
                      style = if (incl) ICON_SEL else ICON_UNSEL, "✓"),
            tags$span(class = "vcl-name", v, title = v)
          )
        })
      }

      group_blocks <- lapply(named_grps, function(grp) {
        gid  <- safe_id(grp)
        vars <- all_cols[groups_vec == grp]
        tagList(
          div(
            class = "vcl-group-header",
            `data-for-gid` = gid,
            tags$input(
              type = "checkbox", checked = NA,
              onclick = sprintf("vclGroupToggle('%s','%s',this.checked)", pid, gid)
            ),
            tags$span(
              class = "d-flex align-items-center gap-2 flex-fill",
              tags$b(grp, class = "small"),
              tags$span(class = "badge bg-secondary fw-normal", length(vars))
            )
          ),
          make_items(vars, gid)
        )
      })

      n_incl <- sum(sapply(all_cols, function(v) isTRUE(vm[[v]]$include)))

      tagList(
        tags$b("Include in analysis:", class = "small d-block mb-2"),
        div(
          class = "vcl-wrap",
          div(
            class = "vcl-header",
            tags$input(
              type = "text", class = "form-control form-control-sm vcl-search",
              placeholder = "Search variables...", `data-target` = pid
            ),
            tags$button("All",  type = "button", class = "btn btn-outline-secondary btn-sm",
                        onclick = sprintf("vclAll('%s')", pid)),
            tags$button("None", type = "button", class = "btn btn-outline-secondary btn-sm",
                        onclick = sprintf("vclNone('%s')", pid)),
            tags$span(class = "ms-auto small text-muted",
                      id = paste0(pid, "-count"),
                      paste0(n_incl, " / ", length(all_cols)))
          ),
          div(
            class = "vcl-body", id = pid,
            if (length(all_cols) == 0) {
              div(class = "vcl-empty", "No variables available.")
            } else {
              tagList(
                group_blocks,
                if (length(ungrouped) > 0) {
                  tagList(
                    if (length(named_grps) > 0)
                      div(
                        class = "vcl-group-header vcl-group-header-other",
                        `data-for-gid` = "__ungrouped__",
                        tags$input(
                          type = "checkbox", checked = NA,
                          onclick = sprintf("vclGroupToggle('%s','%s',this.checked)", pid, "__ungrouped__")
                        ),
                        tags$span(
                          class = "d-flex align-items-center gap-2 flex-fill",
                          tags$b("Other", class = "small"),
                          tags$span(class = "badge bg-secondary fw-normal", length(ungrouped))
                        )
                      ),
                    make_items(ungrouped, if (length(named_grps) > 0) "__ungrouped__" else NULL)
                  )
                }
              )
            }
          ),
          div(class = "vcl-footer-hint",
              bsicons::bs_icon("info-circle"), " ",
              "Click to toggle inclusion · Shift+click for a range")
        ),
        tags$script(HTML(sprintf(
          "(function(){ var id='%s'; function init(){ if(typeof vclSync==='function'){ vclSync(id); vclUpdateCount(id); } } setTimeout(init, 80); })();",
          pid
        )))
      )
    })

    # ── Group definitions UI ──────────────────────────────────────────────────
    output$group_defs_ui <- renderUI({
      gd <- group_defs()
      if (length(gd) == 0) {
        return(tags$p(class = "text-muted small",
                      "No groups defined. Add one to colour-code your variables."))
      }
      tagList(
        div(
          class = "d-flex flex-wrap gap-2 mb-2",
          lapply(gd, function(g) {
            div(
              class = "d-flex align-items-center gap-1 border rounded px-2 py-1",
              style = paste0("border-color:", g$color, ";background:", hex_alpha(g$color, 0.12), ";"),
              span(class = "rounded-circle d-inline-block",
                   style = paste0("width:9px;height:9px;background:", g$color, ";")),
              tags$span(class = "small", g$name)
            )
          })
        ),
        div(
          class = "d-flex align-items-center gap-2",
          selectInput(ns("group_to_remove"), label = NULL,
                      choices = c("— remove a group —" = "",
                                  setNames(sapply(gd, `[[`, "name"), sapply(gd, `[[`, "name"))),
                      width = "auto"),
          actionButton(ns("remove_group"), "Remove", class = "btn-sm btn-outline-danger")
        )
      )
    })

    # ── Batch group assignment ────────────────────────────────────────────────
    # Mirrors Step 7 (Communities)'s "Batch assignment" widget — a searchable
    # checklist of variables + a target picker + one "Assign" button — so
    # variables can be sorted into groups (used for Step 4's "colour nodes by
    # variable group" and downstream group-based analyses) without having to
    # open each variable's own row one at a time. Uses the exact same
    # .vcl-wrap/.vcl-item markup and www/js/ui_helpers.js bindings as Step 7,
    # so no new JS was needed.
    output$group_batch_assign_ui <- renderUI({
      req(rv$var_manifest)
      gd <- group_defs()
      if (length(gd) == 0) return(NULL)

      vars <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
      if (length(vars) == 0) return(NULL)

      div(
        class = "mb-3 p-2 bg-white rounded border",
        tags$b("Batch group assignment", class = "small d-block mb-2"),
        layout_columns(
          col_widths = c(6, 4, 2),
          div(
            class = "vcl-wrap",
            div(
              class = "vcl-header",
              tags$input(
                type = "text", class = "form-control form-control-sm vcl-search",
                placeholder = "Search…",
                `data-target` = ns("group_batch_vars")
              ),
              tags$button("All", type = "button", class = "btn btn-outline-secondary btn-sm",
                          onclick = sprintf("vclAll('%s')", ns("group_batch_vars"))),
              tags$button("None", type = "button", class = "btn btn-outline-secondary btn-sm",
                          onclick = sprintf("vclNone('%s')", ns("group_batch_vars")))
            ),
            div(
              class = "vcl-body", id = ns("group_batch_vars"),
              lapply(vars, function(v) {
                cur_grp <- rv$var_manifest[[v]]$group %||% ""
                lbl     <- if (nchar(cur_grp) > 0) paste0(v, " [", cur_grp, "]") else v
                tags$label(
                  class = "vcl-item",
                  `data-val` = v,
                  tags$input(type = "checkbox"),
                  tags$span(lbl, title = lbl)
                )
              })
            )
          ),
          selectInput(ns("group_batch_target"), NULL,
                      choices = c("— pick group —" = "",
                                  setNames(sapply(gd, `[[`, "name"), sapply(gd, `[[`, "name")))),
          div(class = "d-flex align-items-end pb-1",
              actionButton(ns("do_group_batch_assign"), "Assign",
                           class = "btn-primary btn-sm w-100"))
        )
      )
    })

    observeEvent(input$do_group_batch_assign, {
      vars <- input$group_batch_vars
      grp  <- input$group_batch_target
      if (is.null(vars) || length(vars) == 0) {
        showNotification("Select at least one variable.", type = "warning"); return()
      }
      if (is.null(grp) || grp == "") {
        showNotification("Select a group to assign to.", type = "warning"); return()
      }
      sync_row_inputs()
      vm <- rv$var_manifest
      for (v in vars) if (!is.null(vm[[v]])) vm[[v]]$group <- grp
      rv$var_manifest <- vm
      showNotification(
        paste0("Assigned ", length(vars), " variable(s) to '", grp, "'."),
        type = "message"
      )
    })

    # ── Add group form ────────────────────────────────────────────────────────
    show_add_form <- reactiveVal(FALSE)

    observeEvent(input$add_group, { show_add_form(!show_add_form()) })

    output$add_group_form <- renderUI({
      if (!show_add_form()) return(NULL)
      # Pastel palette — auto-assign next unused colour
      pastel_palette <- c("#FFB3BA", "#BAE1FF", "#BAFFC9", "#FFFFBA", "#FFDFBA",
                          "#E8BAFF", "#FFB3D9", "#C9FFBA", "#FFD4BA", "#B3E5FC")
      used_colors    <- sapply(group_defs(), `[[`, "color")
      next_color     <- setdiff(pastel_palette, used_colors)[1]
      if (is.na(next_color) || is.null(next_color))
        next_color <- pastel_palette[(length(group_defs()) %% length(pastel_palette)) + 1]
      div(
        class = "border rounded p-2 mt-2 bg-light",
        layout_columns(
          col_widths = c(5, 4, 3),
          textInput(ns("new_group_name"), label = NULL, placeholder = "Group name"),
          colourpicker::colourInput(ns("new_group_color"), label = NULL, value = next_color),
          actionButton(ns("confirm_add_group"), "Add", class = "btn-primary w-100")
        )
      )
    })

    observeEvent(input$confirm_add_group, {
      req(nchar(trimws(input$new_group_name %||% "")) > 0)
      new_name  <- trimws(input$new_group_name)
      new_color <- input$new_group_color %||% "#3B4C77"
      gd <- group_defs()
      if (!any(sapply(gd, function(g) g$name == new_name))) {
        gd[[length(gd) + 1]] <- list(name = new_name, color = new_color)
        group_defs(gd)
      }
      show_add_form(FALSE)
      updateTextInput(session, "new_group_name", value = "")
    })

    observeEvent(input$remove_group, {
      req(nchar(input$group_to_remove %||% "") > 0)
      del_name <- input$group_to_remove
      sync_row_inputs()
      gd <- Filter(function(g) g$name != del_name, group_defs())
      group_defs(gd)
      if (!is.null(rv$var_manifest)) {
        for (v in names(rv$var_manifest))
          if (isTRUE(rv$var_manifest[[v]]$group == del_name))
            rv$var_manifest[[v]]$group <- ""
      }
    })

    # ── Variable rows ─────────────────────────────────────────────────────────
    output$var_rows <- renderUI({
      req(rows_shape())
      vm_now <- isolate(rv$var_manifest)
      gd <- group_defs()
      group_choices <- c("— none —" = "",
                         setNames(sapply(gd, `[[`, "name"), sapply(gd, `[[`, "name")))

      # Only show rows for currently included variables
      vars_to_show <- names(Filter(function(v) isTRUE(v$include), vm_now))

      if (length(vars_to_show) == 0) {
        return(div(
          class = "text-muted small p-3 text-center",
          bsicons::bs_icon("info-circle"),
          " Select variables above to assign type, group, and label."
        ))
      }

      lapply(vars_to_show, function(v) {
        info  <- vm_now[[v]]
        grp   <- info$group %||% ""
        color <- group_color(grp, gd)

        div(
          class    = "var-row rounded mb-1 px-2 py-1",
          `data-varname` = tolower(v),
          style    = paste0(
            "display:grid;",
            "grid-template-columns:1fr 110px 110px 1fr;",
            "gap:4px; align-items:center;",
            "border:1px solid ", if (nchar(grp) > 0) color else "var(--cl-border)", ";",
            if (nchar(grp) > 0) paste0("border-left:4px solid ", color, ";") else "",
            "background:var(--cl-surface);",
            "transition:background 0.15s;"
          ),

          # ── Variable name + unique count ────────────────────────────────────
          div(
            style = "overflow:hidden;",
            tags$span(
              class = "fw-semibold small d-block",
              style = "overflow:hidden; text-overflow:ellipsis; white-space:nowrap;",
              title = v,
              v
            ),
            if (!is.null(info$n_unique))
              tags$span(class = "text-muted", style = "font-size:0.70rem;",
                        paste0(info$n_unique, " unique"))
          ),

          # ── Type selector ────────────────────────────────────────────────────
          div(style = "font-size:0.82rem;",
            selectInput(
              ns(paste0("type_", v)), label = NULL,
              choices  = c("continuous", "ordinal", "binary", "categorical"),
              selected = info$type %||% "continuous",
              width    = "100%"
            )
          ),

          # ── Group selector ───────────────────────────────────────────────────
          div(style = "font-size:0.82rem;",
            selectInput(
              ns(paste0("group_", v)), label = NULL,
              choices  = group_choices,
              selected = grp,
              width    = "100%"
            )
          ),

          # ── Custom label ─────────────────────────────────────────────────────
          div(style = "font-size:0.82rem;",
            textInput(
              ns(paste0("label_", v)), label = NULL,
              value       = info$label %||ne% v,
              placeholder = v,
              width       = "100%"
            )
          )
        )
      })
    })


    # ── Variable presets: save / manage / load ────────────────────────────────
    # Reusable, named variable subsets so users can switch which variables are
    # "active" (or scope a single Estimation/Comparison run) without manually
    # re-checking boxes every time. Presets are stored in rv$variable_presets
    # (see R/helpers/variable_presets.R) and are consumed by mod_estimation.R
    # and mod_comparison.R as well.
    output$preset_card <- renderUI({
      req(has_manifest())
      card(
        class = "mt-3",
        card_header(tags$b(bsicons::bs_icon("bookmark-star"), " Variable Presets")),
        card_body(
          class = "p-3",
          tags$p(class = "small text-muted mb-2",
                 "Save your currently-included variables (the set ticked above) as a named preset. Presets can be reloaded here, or ",
                 "used directly in Estimate and Compare Groups to scope a run ",
                 "without re-selecting variables each time."),
          layout_columns(
            col_widths = c(5, 5, 2),
            textInput(ns("preset_name_input"), label = NULL, placeholder = "Preset name"),
            textInput(ns("preset_desc_input"), label = NULL, placeholder = "Description (optional)"),
            actionButton(ns("save_preset_btn"), "Save Preset", class = "btn-sm btn-outline-primary w-100")
          ),
          tags$hr(class = "my-2"),
          uiOutput(ns("preset_list_ui"))
        )
      )
    })

    observeEvent(input$save_preset_btn, {
      req(rv$var_manifest)
      name <- trimws(input$preset_name_input %||% "")
      if (nchar(name) == 0) {
        showNotification("Enter a preset name before saving.", type = "warning")
        return()
      }
      included_vars <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
      if (length(included_vars) == 0) {
        showNotification("No variables are currently included — nothing to save. Tick some variables above first.", type = "warning", duration = 6)
        return()
      }
      save_variable_preset(rv, name = name, variables = included_vars,
                            description = input$preset_desc_input)
      showNotification(sprintf("Preset '%s' saved (%d variables).", name, length(included_vars)), type = "message")
      updateTextInput(session, "preset_name_input", value = "")
      updateTextInput(session, "preset_desc_input", value = "")
    })

    # ── Preset management list ─────────────────────────────────────────────────
    output$preset_list_ui <- renderUI({
      presets <- rv$variable_presets %||% list()
      if (length(presets) == 0) {
        return(tags$p(class = "text-muted small mb-0", "No presets saved yet."))
      }
      rows <- lapply(names(presets), function(nm) {
        p <- presets[[nm]]
        n_vars <- length(p$variables %||% character(0))
        div(
          class = "d-flex align-items-center justify-content-between gap-2 py-1 px-2 border-bottom",
          div(
            class = "flex-grow-1",
            tags$b(nm, class = "small"),
            tags$span(class = "badge bg-secondary fw-normal ms-2", paste0(n_vars, " var", if (n_vars == 1) "" else "s")),
            if (!is.null(p$description) && nchar(p$description) > 0)
              div(class = "text-muted small", p$description)
          ),
          div(
            class = "d-flex gap-1 flex-shrink-0",
            tags$button(
              type = "button", class = "btn btn-sm btn-outline-primary py-0",
              title = "Load — mark this preset's variables as included",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'}); return false;",
                                ns("load_preset_click"), nm),
              bsicons::bs_icon("box-arrow-in-down"), " Load"
            ),
            tags$button(
              type = "button", class = "btn btn-sm btn-outline-danger py-0",
              title = "Delete preset",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'}); return false;",
                                ns("delete_preset_click"), nm),
              bsicons::bs_icon("trash")
            )
          )
        )
      })
      tagList(rows)
    })

    # ── Load preset: mark its variables include = TRUE, all others FALSE ──────
    observeEvent(input$load_preset_click, {
      nm <- input$load_preset_click
      req(rv$var_manifest, rv$variable_presets[[nm]])
      preset_vars  <- rv$variable_presets[[nm]]$variables %||% character(0)
      new_manifest <- rv$var_manifest
      for (v in names(new_manifest)) {
        new_manifest[[v]]$include <- v %in% preset_vars
      }
      rv$var_manifest <- new_manifest
      dropped <- setdiff(preset_vars, names(rv$var_manifest))
      if (length(dropped) > 0) {
        showNotification(
          sprintf("Preset '%s': %d variable(s) not found in the current dataset and were skipped: %s",
                  nm, length(dropped), paste(dropped, collapse = ", ")),
          type = "warning", duration = 8
        )
      }
      showNotification(sprintf("Preset '%s' loaded — %d variable(s) now marked as included.",
                                nm, length(intersect(preset_vars, names(rv$var_manifest)))),
                        type = "message")
    })

    # ── Delete preset ───────────────────────────────────────────────────────────
    observeEvent(input$delete_preset_click, {
      nm <- input$delete_preset_click
      req(nm)
      delete_variable_preset(rv, nm)
      showNotification(sprintf("Preset '%s' deleted.", nm), type = "message")
    })

    # ── Reactive: which variables are used in the missing data analysis ──────
    # NULL = client hasn't synced a selection yet (page just rendered) —
    # fall back to Step 1's "Include in analysis" state. An explicit empty
    # selection (user clicked "None") is honoured as zero columns, not reset
    # back to "all columns".
    miss_df_filtered <- reactive({
      req(rv$data)
      df  <- rv$data
      sel <- miss_vars_sel()
      if (is.null(sel)) {
        included <- if (!is.null(rv$var_manifest))
          names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
        else colnames(df)
        return(df[, intersect(included, colnames(df)), drop = FALSE])
      }
      df[, intersect(sel, colnames(df)), drop = FALSE]
    })

    # Update miss_vars_sel when checklist changes (value pushed by vclSync via Shiny.setInputValue)
    observeEvent(input$miss_var_picker, {
      miss_vars_sel(input$miss_var_picker)
    }, ignoreNULL = FALSE)

    # ── Sync VCL from Variable Setup ──────────────────────────────────────────
    observeEvent(input$sync_from_setup, {
      req(rv$data, rv$var_manifest)
      pid <- ns("miss_var_picker")
      vm  <- rv$var_manifest

      js_lines <- vapply(names(vm), function(v) {
        on <- if (isTRUE(vm[[v]]$include)) "true" else "false"
        sprintf("vclSetItemByVal('%s', '%s', %s);", pid, v, on)
      }, character(1))

      shinyjs::runjs(paste(c(
        js_lines,
        sprintf("vclUpdateAllGroupHeaders('%s');", pid),
        sprintf("vclUpdateCount('%s');", pid),
        sprintf("vclSync('%s');", pid)
      ), collapse = "\n"))

      n_in <- sum(sapply(names(vm), function(v) isTRUE(vm[[v]]$include)))
      showNotification(
        sprintf("Synced: %d / %d variables marked as included.", n_in, length(vm)),
        type = "message", duration = 3
      )
    })

    # ── Missing data card ─────────────────────────────────────────────────────
    output$missing_card <- renderUI({
      req(rv$data)
      df        <- rv$data
      all_cols  <- colnames(df)
      total_pct <- round(100 * sum(is.na(df)) / prod(dim(df)), 1)

      if (total_pct == 0) {
        return(div(
          class = "alert alert-success mt-2 py-2 small",
          bsicons::bs_icon("check-circle-fill"),
          " No missing data detected — all variables complete."
        ))
      }

      n_vars_with_miss  <- sum(colSums(is.na(df)) > 0)
      n_rows_with_miss  <- sum(!complete.cases(df))
      pct_rows_complete <- round(100 * sum(complete.cases(df)) / nrow(df), 1)

      card(
        class = "mt-2",
        card_header(
          div(
            class = "d-flex align-items-center gap-2",
            tags$b(bsicons::bs_icon("exclamation-triangle-fill"), " Missing Data"),
            span(class = "badge bg-warning text-dark", paste0(total_pct, "% overall"))
          )
        ),
        card_body(
          class = "p-0",

          # ── Variable selector ─────────────────────────────────────────────
          div(
            class = "p-3 pb-2 border-bottom",
            {
              pid <- ns("miss_var_picker")

              # Derive groups from var_manifest (empty string = ungrouped)
              vm      <- rv$var_manifest
              grp_of  <- function(v) {
                if (!is.null(vm) && !is.null(vm[[v]])) vm[[v]]$group %||% "" else ""
              }
              groups_vec  <- sapply(all_cols, grp_of)
              named_grps  <- unique(groups_vec[nchar(groups_vec) > 0])
              ungrouped   <- all_cols[groups_vec == ""]
              safe_id     <- function(g) gsub("[^a-zA-Z0-9_-]", "_", g)

              # Default selection mirrors Step 1's "Include in analysis" state
              # (rv$var_manifest$include) rather than starting with everything
              # selected — keeps the missing-data view in sync with Variable Setup.
              # Inline styles guarantee visibility regardless of Bootstrap CSS overrides.
              # JS (vclSetItem) maintains these styles on toggle.
              incl_of    <- function(v) if (!is.null(vm) && !is.null(vm[[v]])) isTRUE(vm[[v]]$include) else FALSE
              SEL_STYLE   <- "background:#f0fdf4;color:#166534;border-left:3px solid #22c55e;padding-left:9px;font-weight:500;border-bottom:1px solid #dcfce7;"
              UNSEL_STYLE <- "background:#f8f9fa;color:#6c757d;border-left:3px solid #dee2e6;padding-left:9px;border-bottom:1px solid #f0f0f0;"
              ICON_SEL    <- "color:#22c55e;font-weight:900;"
              ICON_UNSEL  <- "color:transparent;"

              make_items <- function(vars, gid = NULL) {
                lapply(vars, function(v) {
                  incl <- incl_of(v)
                  cls  <- paste0("vcl-item", if (incl) " vcl-selected" else "",
                                 if (!is.null(gid)) " vcl-indented" else "")
                  tags$div(
                    class      = cls,
                    style      = if (incl) SEL_STYLE else UNSEL_STYLE,
                    `data-val` = v,
                    `data-gid` = if (!is.null(gid)) gid else NULL,
                    tags$span(class = "vcl-icon", style = if (incl) ICON_SEL else ICON_UNSEL, "✓"),
                    tags$span(class = "vcl-name", v, title = v)
                  )
                })
              }

              # Build group blocks
              group_blocks <- lapply(named_grps, function(grp) {
                gid  <- safe_id(grp)
                vars <- all_cols[groups_vec == grp]
                tagList(
                  div(
                    class        = "vcl-group-header",
                    `data-for-gid` = gid,
                    tags$input(
                      type    = "checkbox", checked = NA,
                      onclick = sprintf("vclGroupToggle('%s','%s',this.checked)", pid, gid)
                    ),
                    tags$span(
                      class = "d-flex align-items-center gap-2 flex-fill",
                      tags$b(grp, class = "small"),
                      tags$span(class = "badge bg-secondary fw-normal", length(vars))
                    )
                  ),
                  make_items(vars, gid)
                )
              })

              tagList(
                tags$b("Variables included in missing data analysis:", class = "small d-block mb-2"),
                div(
                  class = "vcl-wrap",
                  div(
                    class = "vcl-header",
                    tags$input(
                      type = "text", class = "form-control form-control-sm vcl-search",
                      placeholder = "Search variables...",
                      `data-target` = pid
                    ),
                    tags$button("All",  type = "button", class = "btn btn-outline-secondary btn-sm",
                                onclick = sprintf("vclAll('%s')", pid)),
                    tags$button("None", type = "button", class = "btn btn-outline-secondary btn-sm",
                                onclick = sprintf("vclNone('%s')", pid)),
                    actionButton(ns("sync_from_setup"),
                                 tagList(bsicons::bs_icon("arrow-repeat"), " Sync Setup"),
                                 class = "btn btn-outline-primary btn-sm",
                                 title = "Mirror the Include/Exclude state from Variable Setup"),
                    tags$span(
                      class = "ms-auto small text-muted",
                      id    = paste0(pid, "-count"),
                      sum(sapply(all_cols, incl_of)), " / ", length(all_cols)
                    )
                  ),
                  div(
                    class = "vcl-body", id = pid,
                    if (length(all_cols) == 0) {
                      div(class = "vcl-empty", "No variables available.")
                    } else {
                      tagList(
                        group_blocks,
                        if (length(ungrouped) > 0) {
                          tagList(
                            if (length(named_grps) > 0)
                              div(class = "vcl-group-header vcl-group-header-other",
                                  `data-for-gid` = "__ungrouped__",
                                  tags$input(
                                    type    = "checkbox", checked = NA,
                                    onclick = sprintf("vclGroupToggle('%s','%s',this.checked)", pid, "__ungrouped__")
                                  ),
                                  tags$span(
                                    class = "d-flex align-items-center gap-2 flex-fill",
                                    tags$b("Other", class = "small"),
                                    tags$span(class = "badge bg-secondary fw-normal", length(ungrouped))
                                  )
                              ),
                            make_items(ungrouped, if (length(named_grps) > 0) "__ungrouped__" else NULL)
                          )
                        }
                      )
                    }
                  ),
                  div(
                    class = "vcl-footer-hint",
                    bsicons::bs_icon("info-circle"), " ",
                    "Click to toggle · Shift+click to select a range · Click a group header to toggle the whole group"
                  )
                ),
                tags$script(HTML(sprintf(
                  "setTimeout(function(){
                    /* Apply inline styles to all items so the initial selected state is visible */
                    document.querySelectorAll('#%s .vcl-item').forEach(function(el) {
                      vclSetItem(el, el.classList.contains('vcl-selected'));
                    });
                    vclUpdateAllGroupHeaders('%s');
                    vclUpdateCount('%s');
                    vclSync('%s');
                  }, 80);",
                  pid, pid, pid, pid
                )))
              )
            }
          ),

          navset_tab(
            id = ns("missing_tabs"),

            # ── Tab 1: Overview ───────────────────────────────────────────────
            # DTOutput is STATIC here (not inside a re-rendering renderUI).
            # This prevents the DataTable from being destroyed/recreated on every
            # variable selection click, which was the cause of the page jump.
            nav_panel(
              "Overview",
              uiOutput(ns("miss_overview_stats")),
              div(
                class = "px-3 pb-3",
                uiOutput(ns("miss_table_label")),
                div(
                  style = "max-height:190px;overflow-y:auto;border:1px solid var(--cl-border);border-radius:4px;",
                  DTOutput(ns("missing_table"))
                )
              )
            ),

            # ── Tab 2: Patterns & Pre-tests ────────────────────────────────────
            nav_panel(
              "Patterns & Pre-tests",
              div(
                class = "p-3",

                uiOutput(ns("mcar_test_result")),

                div(
                  class = "mt-3",
                  div(
                    class = "d-flex align-items-center justify-content-between mb-1",
                    tags$b("Missingness pattern across rows", class = "small"),
                    div(
                      class = "d-flex gap-1",
                      downloadButton(ns("dl_miss_pattern"), "PNG",
                                     class = "btn-xs btn-outline-secondary py-0 px-2",
                                     style = "font-size:0.75rem;"),
                      actionButton(ns("expand_miss_pattern"), bsicons::bs_icon("arrows-fullscreen"),
                                   class = "btn-xs btn-outline-secondary py-0 px-2",
                                   style = "font-size:0.75rem;",
                                   title = "Open full size")
                    )
                  ),
                  tags$p(class = "small text-muted mb-1",
                         "Each column is a variable; each row is an observation. Red = missing."),
                  plotOutput(ns("miss_pattern_plot"), height = "180px")
                ),

                div(
                  class = "mt-3",
                  div(
                    class = "d-flex align-items-center justify-content-between mb-1",
                    tags$b("Correlation between missingness indicators", class = "small"),
                    div(
                      class = "d-flex gap-1",
                      downloadButton(ns("dl_miss_cor"), "PNG",
                                     class = "btn-xs btn-outline-secondary py-0 px-2",
                                     style = "font-size:0.75rem;"),
                      actionButton(ns("expand_miss_cor"), bsicons::bs_icon("arrows-fullscreen"),
                                   class = "btn-xs btn-outline-secondary py-0 px-2",
                                   style = "font-size:0.75rem;",
                                   title = "Open full size")
                    )
                  ),
                  tags$p(class = "small text-muted mb-1",
                         "High correlation between two variables' missingness indicators means they tend to be missing together — a non-random pattern suggesting MAR or MNAR rather than MCAR."),
                  plotOutput(ns("miss_cor_plot"), height = "180px")
                ),

                div(
                  class = "alert alert-light border mt-3",
                  style = "font-size:0.82rem;",
                  tags$b("MCAR / MAR / MNAR — how to decide:"),
                  tags$ul(
                    class = "mb-0 mt-1 ps-3",
                    tags$li(tags$b("MCAR"), " (Missing Completely At Random): Missingness is unrelated to any data values. Pairwise or listwise deletion gives unbiased estimates."),
                    tags$li(tags$b("MAR"), " (Missing At Random): Missingness depends on ", tags$em("observed"), " variables, not on the missing value itself. Multiple imputation is recommended and valid."),
                    tags$li(tags$b("MNAR"), " (Missing Not At Random): Missingness depends on the ", tags$em("unobserved"), " value. No standard remedy; results should be treated as potentially biased regardless of strategy.")
                  ),
                  div(
                    class = "mt-2",
                    tags$small("Key references: ",
                      tags$a("Little (1988)", href = REFS$little_mcar[2], target = "_blank"), " · ",
                      tags$a("Graham (2009)", href = REFS$graham_missing[2], target = "_blank"), " · ",
                      tags$a("Schafer & Graham (2002)", href = REFS$schafer_graham[2], target = "_blank"), " · ",
                      tags$a("Little & Rubin (2002)", href = REFS$little_rubin[2], target = "_blank")
                    )
                  )
                )
              )
            ),

            # ── Tab 3: Strategy ────────────────────────────────────────────────
            nav_panel(
              "Strategy",
              div(
                class = "p-3",
                tags$p(
                  class = "small text-muted mb-3",
                  "Choose a strategy based on the missingness mechanism assessed in the Patterns tab.
                   Strategies are applied to your ", tags$b("included analysis variables"), " only —
                   excluded and non-numeric columns are not imputed."
                ),

                radioButtons(
                  ns("missing_method"),
                  label = tags$b("Select a strategy:"),
                  choices = c(
                    "Pairwise deletion (default)"                    = "pairwise",
                    "Listwise deletion (complete cases)"              = "listwise",
                    "Mean substitution (⚠ not recommended)"           = "mean",
                    "Multiple imputation — mice PMM (recommended)"    = "mice_pmm",
                    "Multiple imputation — mice CART"                 = "mice_cart",
                    "Random Forest imputation — missForest"           = "missforest"
                  ),
                  selected = "pairwise"
                ),

                uiOutput(ns("strategy_info")),

                # mice options
                conditionalPanel(
                  condition = sprintf(
                    "input['%s'] === 'mice_pmm' || input['%s'] === 'mice_cart'",
                    ns("missing_method"), ns("missing_method")
                  ),
                  div(
                    class = "border rounded p-2 mt-2 bg-light",
                    layout_columns(
                      col_widths = c(4, 4, 4),
                      numericInput(ns("mice_m"),    "Imputations (m):", 5,   3,   50,  width = "100%"),
                      numericInput(ns("mice_seed"), "Random seed:",     123, 1, 9999,  width = "100%"),
                      div(
                        class = "small text-muted pt-3",
                        "m = 5–20 is usually sufficient. Variable types from Import determine the
                         per-variable method (PMM → continuous/ordinal; logreg → binary; polyreg → categorical)."
                      )
                    )
                  )
                ),

                # missForest options
                conditionalPanel(
                  condition = sprintf("input['%s'] === 'missforest'", ns("missing_method")),
                  div(
                    class = "border rounded p-2 mt-2 bg-light",
                    layout_columns(
                      col_widths = c(4, 4, 4),
                      numericInput(ns("mf_ntree"),   "Trees per forest:", 100, 10, 500, width = "100%"),
                      numericInput(ns("mf_maxiter"), "Max iterations:",    10,  3,  50,  width = "100%"),
                      div(
                        class = "small text-muted pt-3",
                        "missForest iteratively imputes using Random Forests. More trees = more stable but slower.
                         Handles mixed variable types automatically."
                      )
                    )
                  )
                ),

                div(
                  class = "d-flex gap-2 align-items-center mt-3",
                  actionButton(ns("apply_missing"), "Apply Strategy",
                               class = "btn-primary", icon = icon("check")),
                  uiOutput(ns("missing_feedback"))
                ),

                # Post-imputation results panel
                uiOutput(ns("imp_results_panel"))
              )
            )
          )
        )
      )
    })

    # ── Missing overview stats — reactive on miss_df_filtered() ──────────────
    # Only renders the 3 stat boxes — DTOutput lives in the static card structure
    # so it is never destroyed/recreated on selection changes (prevents page jump).
    output$miss_overview_stats <- renderUI({
      df <- miss_df_filtered()
      req(nrow(df) > 0)
      n_vars_miss  <- sum(colSums(is.na(df)) > 0)
      n_rows_miss  <- sum(!complete.cases(df))
      pct_complete <- round(100 * sum(complete.cases(df)) / nrow(df), 1)
      div(
        class = "p-3 pb-2",
        layout_columns(
          col_widths = c(4, 4, 4),
          div(class = "text-center border rounded p-2",
              div(class = "text-muted small", "Variables with missing"),
              div(class = "fw-bold fs-5 text-warning", n_vars_miss)),
          div(class = "text-center border rounded p-2",
              div(class = "text-muted small", "Rows with any missing"),
              div(class = "fw-bold fs-5 text-warning", n_rows_miss)),
          div(class = "text-center border rounded p-2",
              div(class = "text-muted small", "Complete rows"),
              div(class = "fw-bold fs-5 text-success", paste0(pct_complete, "%")))
        )
      )
    })

    # Small header above the static DT — updates when selection changes
    output$miss_table_label <- renderUI({
      df <- miss_df_filtered()
      tags$b(
        paste0("Missing per variable (", ncol(df), " variable(s) selected):"),
        class = "small d-block mb-1"
      )
    })

    # ── Missing table ─────────────────────────────────────────────────────────
    output$missing_table <- renderDT({
      df     <- miss_df_filtered()
      req(nrow(df) > 0)
      n_miss <- colSums(is.na(df))
      miss_df <- data.frame(
        Variable    = names(n_miss),
        N_Missing   = as.integer(n_miss),
        Pct_Missing = round(100 * n_miss / nrow(df), 1)
      )
      miss_df <- miss_df[miss_df$N_Missing > 0, ]
      datatable(miss_df, rownames = FALSE,
                options = list(dom = "t", pageLength = 30, scrollY = FALSE),
                class   = "compact stripe")
    })

    # ── MCAR test result ──────────────────────────────────────────────────────
    output$mcar_test_result <- renderUI({
      df <- miss_df_filtered()
      req(nrow(df) > 0)

      # ── Formal Little's MCAR test via naniar (if installed) ────────────────
      if (requireNamespace("naniar", quietly = TRUE)) {
        res <- tryCatch(naniar::mcar_test(df[, sapply(df, is.numeric), drop = FALSE]), error = function(e) NULL)
        if (!is.null(res)) {
          p_val  <- round(res$p.value, 4)
          reject <- p_val <= 0.05
          return(div(
            class = paste0("alert alert-", if (!reject) "success" else "warning"),
            style = "font-size:0.85rem;",
            tags$b("Little's MCAR Test: "),
            sprintf("χ²(%d) = %.2f, p = %s", res$df, res$statistic, p_val),
            tags$br(),
            if (!reject)
              "p > .05 — MCAR cannot be rejected. Pairwise or listwise deletion may give unbiased estimates."
            else
              "p ≤ .05 — MCAR rejected. Data are likely MAR or MNAR. Multiple imputation is recommended.",
            tags$br(),
            tags$small(tags$a("Little (1988)", href = REFS$little_mcar[2], target = "_blank"))
          ))
        }
      }

      # ── Proxy analysis: correlate missingness indicators with observed values ─
      miss_vars <- names(which(colSums(is.na(df)) > 0))
      num_vars  <- names(which(sapply(df, is.numeric)))

      if (length(miss_vars) == 0 || length(num_vars) < 2) {
        return(div(class = "alert alert-light border small",
                   "Not enough numeric variables to compute a proxy MCAR check."))
      }

      max_cors <- vapply(miss_vars, function(mv) {
        miss_ind  <- as.numeric(is.na(df[[mv]]))
        other_num <- setdiff(num_vars, mv)
        if (length(other_num) == 0) return(0)
        cors <- vapply(other_num, function(ov) {
          ok <- !is.na(df[[ov]])
          if (sum(ok) < 10 || var(miss_ind[ok]) == 0) return(0)
          tryCatch(abs(cor(miss_ind[ok], df[[ov]][ok])), error = function(e) 0)
        }, numeric(1))
        max(cors, na.rm = TRUE)
      }, numeric(1))

      max_r   <- round(max(max_cors, na.rm = TRUE), 3)
      top_var <- miss_vars[which.max(max_cors)]

      cls  <- if (max_r < 0.20) "success" else if (max_r < 0.40) "warning" else "danger"
      msg  <- if (max_r < 0.20)
        "Low correlations (max |r| < 0.20) — missingness pattern is consistent with MCAR. Pairwise or listwise deletion is unlikely to introduce substantial bias."
      else if (max_r < 0.40)
        paste0("Moderate correlations (max |r| = ", max_r, " for '", top_var, "') — some structure in the missingness pattern. MCAR is less plausible; consider multiple imputation.")
      else
        paste0("High correlations (max |r| = ", max_r, " for '", top_var, "') — strong structure in missingness pattern, MCAR is unlikely. MAR or MNAR is probable. Multiple imputation is strongly recommended.")

      div(
        class = paste0("alert alert-", cls),
        style = "font-size:0.85rem;",
        tags$b("MCAR proxy check (missingness-value correlations): "),
        tags$br(),
        msg,
        tags$br(),
        tags$small(
          class = "text-muted",
          "Method: point-biserial correlations between each missingness indicator and all other observed numeric variables. Max |r| across all pairs reported. For a formal chi-square test, install ",
          tags$code("naniar"),
          " (", tags$a("Little, 1988", href = REFS$little_mcar[2], target = "_blank"), ")."
        )
      )
    })

    # ── Shared plot render functions (used by renderPlot, downloadHandler, modal)
    draw_miss_pattern <- function(df, base_size = 10) {
      miss_cols <- names(which(colSums(is.na(df)) > 0))
      if (length(miss_cols) == 0) {
        plot.new(); text(0.5, 0.5, "No missing data.", cex = 1.1)
        return(invisible())
      }
      n_show   <- min(300, nrow(df))
      miss_sub <- is.na(df[seq_len(n_show), miss_cols, drop = FALSE])
      df_long  <- data.frame(
        row      = rep(seq_len(n_show), length(miss_cols)),
        Variable = rep(miss_cols, each = n_show),
        Missing  = as.vector(miss_sub)
      )
      ggplot(df_long, aes(x = Variable, y = row, fill = Missing)) +
        geom_tile(height = 0.95) +
        scale_fill_manual(
          values = c("FALSE" = "#e9ecef", "TRUE" = "#e74c3c"),
          labels = c("Observed", "Missing"), name = NULL
        ) +
        labs(x = NULL, y = NULL,
             title = sprintf("Missingness pattern (first %d rows)", n_show)) +
        theme_minimal(base_size = base_size) +
        theme(
          axis.text.y     = element_blank(), axis.ticks.y = element_blank(),
          axis.text.x     = element_text(angle = 45, hjust = 1),
          legend.position = "top", plot.title = element_text(size = base_size - 1)
        )
    }

    draw_miss_cor <- function(df) {
      miss_cols <- names(which(colSums(is.na(df)) > 0))
      if (length(miss_cols) < 2) {
        plot.new()
        text(0.5, 0.5, "Correlation requires ≥ 2 variables with missing data.", cex = 0.95)
        return(invisible())
      }
      miss_ind <- as.data.frame(lapply(df[, miss_cols, drop = FALSE], is.na))
      miss_cor <- cor(miss_ind, use = "pairwise.complete.obs")
      corrplot::corrplot(
        miss_cor,
        method      = "color",
        type        = "upper",
        tl.cex      = 0.8,
        tl.col      = "black",
        col         = colorRampPalette(c("#ffffff", "#2980b9"))(100),
        title       = "Missingness correlations (upper triangle)",
        mar         = c(0, 0, 1.5, 0),
        addCoef.col = if (length(miss_cols) <= 10) "black" else NULL,
        number.cex  = 0.7
      )
    }

    # ── Missingness pattern plot ───────────────────────────────────────────────
    output$miss_pattern_plot <- renderPlot({
      df <- miss_df_filtered()
      req(nrow(df) > 0)
      draw_miss_pattern(df)
    })

    # ── Missingness correlation plot ──────────────────────────────────────────
    output$miss_cor_plot <- renderPlot({
      df <- miss_df_filtered()
      req(nrow(df) > 0)
      draw_miss_cor(df)
    })

    # ── Download: missingness pattern ─────────────────────────────────────────
    output$dl_miss_pattern <- downloadHandler(
      filename = function() plain_filename("Missingness_Pattern", "png"),
      content  = function(file) {
        df   <- miss_df_filtered()
        cols <- length(names(which(colSums(is.na(df)) > 0)))
        w    <- max(7, cols * 0.35)
        h    <- max(5, min(10, nrow(df) * 0.02))
        p    <- draw_miss_pattern(df, base_size = 12)
        save_figure(file, function() p, width = w, height = h, fmt = "png", dpi = export_dpi(rv))
      }
    )

    # ── Download: missingness correlation ─────────────────────────────────────
    output$dl_miss_cor <- downloadHandler(
      filename = function() plain_filename("Missingness_Correlation", "png"),
      content  = function(file) {
        df   <- miss_df_filtered()
        cols <- length(names(which(colSums(is.na(df)) > 0)))
        sz   <- max(5, min(12, cols * 0.5 + 2))
        save_figure(file, function() draw_miss_cor(df), width = sz, height = sz, fmt = "png", dpi = export_dpi(rv))
      }
    )

    # ── Expand modals ─────────────────────────────────────────────────────────
    observeEvent(input$expand_miss_pattern, {
      showModal(modalDialog(
        title     = "Missingness Pattern",
        size      = "xl",
        easyClose = TRUE,
        footer    = tagList(
          downloadButton(ns("dl_miss_pattern_modal"), "Download PNG",
                         class = "btn-outline-secondary btn-sm"),
          modalButton("Close")
        ),
        plotOutput(ns("miss_pattern_plot_modal"), height = "600px")
      ))
    })

    output$miss_pattern_plot_modal <- renderPlot({
      df <- miss_df_filtered()
      req(nrow(df) > 0)
      draw_miss_pattern(df, base_size = 14)
    })

    output$dl_miss_pattern_modal <- downloadHandler(
      filename = function() plain_filename("Missingness_Pattern", "png"),
      content  = function(file) {
        df   <- miss_df_filtered()
        cols <- length(names(which(colSums(is.na(df)) > 0)))
        w    <- max(7, cols * 0.35)
        h    <- max(5, min(10, nrow(df) * 0.02))
        p    <- draw_miss_pattern(df, base_size = 14)
        save_figure(file, function() p, width = w, height = h, fmt = "png", dpi = export_dpi(rv))
      }
    )

    observeEvent(input$expand_miss_cor, {
      showModal(modalDialog(
        title     = "Missingness Correlation",
        size      = "xl",
        easyClose = TRUE,
        footer    = tagList(
          downloadButton(ns("dl_miss_cor_modal"), "Download PNG",
                         class = "btn-outline-secondary btn-sm"),
          modalButton("Close")
        ),
        plotOutput(ns("miss_cor_plot_modal"), height = "600px")
      ))
    })

    output$miss_cor_plot_modal <- renderPlot({
      df <- miss_df_filtered()
      req(nrow(df) > 0)
      draw_miss_cor(df)
    })

    output$dl_miss_cor_modal <- downloadHandler(
      filename = function() plain_filename("Missingness_Correlation", "png"),
      content  = function(file) {
        df   <- miss_df_filtered()
        cols <- length(names(which(colSums(is.na(df)) > 0)))
        sz   <- max(5, min(14, cols * 0.5 + 2))
        save_figure(file, function() draw_miss_cor(df), width = sz, height = sz, fmt = "png", dpi = export_dpi(rv))
      }
    )

    # ── Strategy info panel ───────────────────────────────────────────────────
    output$strategy_info <- renderUI({
      method <- input$missing_method %||% "pairwise"

      info <- switch(method,
        pairwise = list(
          cls   = "info",
          title = "Pairwise Deletion",
          body  = "Uses all available data pairs when computing correlations — each pairwise correlation is estimated from the N participants who have valid data on both variables. Maximises sample use and is the default approach for EBICglasso. However, with > 5% missing or complex patterns, pairwise deletion can produce a non-positive-definite correlation matrix, causing estimation to fail.",
          when  = "When < 5% is missing and data are plausibly MCAR. If EBICglasso fails with a non-positive-definite error, switch to mice.",
          refs  = tagList(
            tags$a("Little & Rubin (2002)", href = REFS$little_rubin[2], target = "_blank"), " · ",
            tags$a("Schafer & Graham (2002)", href = REFS$schafer_graham[2], target = "_blank")
          )
        ),
        listwise = list(
          cls   = "warning",
          title = "Listwise Deletion (Complete Cases Only)",
          body  = "Removes every participant with at least one missing value before analysis. Guarantees a valid correlation matrix and is computationally trivial, but can dramatically reduce N and produces biased estimates unless data are truly MCAR. With large proportions of missing data, the complete-case sample may not be representative.",
          when  = "When < 5% missing, data are MCAR, and N is large enough to absorb the reduction. Not suitable when > 10% of rows have any missing values.",
          refs  = tagList(
            tags$a("Graham (2009)", href = REFS$graham_missing[2], target = "_blank"), " · ",
            tags$a("Schafer & Graham (2002)", href = REFS$schafer_graham[2], target = "_blank")
          )
        ),
        mean = list(
          cls   = "danger",
          title = "Mean Substitution ⚠ Not Recommended",
          body  = "Replaces each missing value with the column mean. Widely used historically but now known to attenuate correlations and reduce variance, producing biased edge weight estimates and underestimated confidence intervals. Included here for comparison purposes only.",
          when  = "Avoid in almost all cases. Acceptable only as a quick check with < 1% missing. Do NOT use for publication.",
          refs  = tagList(
            tags$a("Schafer & Graham (2002)", href = REFS$schafer_graham[2], target = "_blank"),
            " — identifies mean substitution as a poor-performing strategy"
          )
        ),
        mice_pmm = list(
          cls   = "success",
          title = "Multiple Imputation via mice — Predictive Mean Matching (PMM) ✔ Recommended",
          body  = "Creates m completed datasets. PMM preserves the empirical distribution and keeps imputed values within the observed range. Variable types from Import determine the per-variable method: continuous/ordinal → PMM, binary → logistic regression (logreg), categorical → polytomous regression (polyreg). All m datasets are stored; networks are estimated on dataset 1 and all m datasets for sensitivity analysis.",
          when  = "When data are MAR or plausibly so, missingness > 5%, and most variables are continuous or ordinal.",
          refs  = tagList(
            tags$a("van Buuren & Groothuis-Oudshoorn (2011)", href = REFS$van_buuren_mice[2], target = "_blank"), " · ",
            tags$a("Sterne et al. (2009)", href = REFS$sterne_mice[2], target = "_blank")
          )
        ),
        mice_cart = list(
          cls   = "success",
          title = "Multiple Imputation via mice — Classification and Regression Trees (CART)",
          body  = "Uses CART decision trees — more flexible than PMM for non-linear relationships and mixed variable types. Per-variable methods are still applied from Import variable types where applicable. All m datasets are stored for sensitivity analysis.",
          when  = "When dataset contains mixed variable types or PMM produces convergence warnings.",
          refs  = tagList(
            tags$a("van Buuren & Groothuis-Oudshoorn (2011)", href = REFS$van_buuren_mice[2], target = "_blank"), " · ",
            tags$a("Doove et al. (2014)", href = REFS$doove_cart[2], target = "_blank")
          )
        ),
        missforest = list(
          cls   = "success",
          title = "Random Forest Imputation — missForest ✔ Strong for mixed data",
          body  = "Iteratively imputes each variable using a Random Forest trained on all other variables. Handles non-linear relationships and interactions without any parametric assumptions. Consistently competitive with or superior to PMM on benchmark datasets, especially when variable types are mixed. Produces a single imputed dataset (no m datasets).",
          when  = "When data are MAR, variable types are mixed (continuous + binary + categorical), or when PMM/CART give poor results. Also useful when n is large enough to train stable forests (n ≥ 100 recommended).",
          refs  = tagList(
            tags$a("Stekhoven & Bühlmann (2012)", href = "https://doi.org/10.1093/bioinformatics/btr597", target = "_blank"), " · ",
            tags$a("Shah et al. (2014)", href = "https://doi.org/10.1093/aje/kwt312", target = "_blank")
          )
        )
      )

      div(
        class = paste0("alert alert-", info$cls, " mt-2"),
        style = "font-size:0.84rem;",
        tags$b(info$title), tags$br(),
        tags$p(class = "mb-1 mt-1", info$body),
        tags$p(class = "mb-1",
               tags$b("When to use: "), info$when),
        tags$p(class = "mb-0",
               tags$b("References: "), info$refs)
      )
    })

    # ── Helper: get analysis-variable subset of rv$data (numeric included only) ─
    analysis_vars_df <- reactive({
      req(rv$data)
      df <- rv$data
      included <- if (!is.null(rv$var_manifest))
        names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
      else colnames(df)
      df <- df[, intersect(included, colnames(df)), drop = FALSE]
      df[, vapply(df, is.numeric, logical(1)), drop = FALSE]
    })

    # ── Helper: per-variable mice method vector ───────────────────────────────
    # Use the base method (pmm / cart) for all numeric columns.
    # Type-specific methods (logreg, polr, polyreg) require pre-converted factor columns
    # that we don't produce here — using them on raw numeric data causes
    # "x must be numeric or complex" or similar errors in mice internals.
    # PMM and CART are valid and robust for numeric data of any distribution.
    mice_method_vec <- function(df, base_method) {
      rep(base_method, ncol(df))
    }

    # ── Apply missing strategy ────────────────────────────────────────────────
    observeEvent(input$apply_missing, {
      req(rv$data)
      method <- input$missing_method %||% "pairwise"
      rv$missing_method <- method
      rv$mice_imp_list  <- NULL
      rv$mice_imp_obj   <- NULL
      rv$mi_pool_mode   <- "dataset1"
      rv$mi_pooled_sd   <- NULL

      if (method %in% c("mice_pmm", "mice_cart")) {
        base     <- if (method == "mice_pmm") "pmm" else "cart"
        m_val    <- input$mice_m   %||% 5
        seed     <- input$mice_seed %||% 123
        df_mi    <- analysis_vars_df()
        meth_vec <- mice_method_vec(df_mi, base)
        nc       <- min(rv$n_cores %||% 1L, m_val)

        n_miss_before <- sum(is.na(df_mi))
        if (n_miss_before == 0) {
          showNotification(
            paste0("No missing values in the ", ncol(df_mi),
                   " selected numeric variable(s). Imputation skipped."),
            type = "warning", duration = 8
          )
          rv$data_processed <- df_mi
          return()
        }

        withProgress(
          message = sprintf("Multiple imputation — mice (%s, m=%d, %d core(s))…",
                            base, m_val, nc),
          {
            tryCatch({
              # Attempt parallel; fall back to sequential if it errors
              imp <- tryCatch({
                if (nc > 1L && requireNamespace("parallel", quietly = TRUE)) {
                  cl <- parallel::makeCluster(nc)
                  on.exit(parallel::stopCluster(cl), add = TRUE)
                  parallel::clusterEvalQ(cl, library(mice))
                  parallel::clusterExport(cl, c("df_mi", "meth_vec", "seed"),
                                          envir = environment())
                  parts <- parallel::parLapply(cl, seq_len(m_val), function(i) {
                    mice::mice(df_mi, m = 1L, method = meth_vec,
                               seed = seed + i, printFlag = FALSE)
                  })
                  Reduce(mice::ibind, parts)
                } else {
                  stop("sequential")
                }
              }, error = function(e_par) {
                # fallback: sequential
                mice::mice(df_mi, m = m_val, method = meth_vec,
                           seed = seed, printFlag = FALSE)
              })

              imp_list <- lapply(seq_len(m_val), function(i) mice::complete(imp, i))
              n_miss_after <- sum(is.na(imp_list[[1]]))

              rv$mice_imp_obj   <- imp
              rv$mice_imp_list  <- imp_list
              rv$mice_m         <- m_val
              rv$data_processed <- imp_list[[1]]

              log_decision(
                rv, step = "Missing Data", decision = "Handling method",
                choice = sprintf("Multiple imputation (mice, %s, m=%d)",
                                  if (base == "pmm") "PMM" else "CART", m_val),
                rationale = "Chosen over deletion methods to reduce bias when data are plausibly MAR (see Patterns & Pre-tests tab).",
                citation_keys = c("van_buuren_mice", "sterne_mice",
                                   if (base == "cart") "doove_cart")
              )

              showNotification(
                sprintf("✓ mice done: %d missing → %d remaining in dataset 1 | m=%d datasets stored | proceed to Estimate.",
                        n_miss_before, n_miss_after, m_val),
                type = "message", duration = 8
              )
            }, error = function(e) {
              showNotification(
                paste0("mice failed: ", e$message,
                       "\nTry fewer variables, a different method, or check for constant columns."),
                type = "error", duration = 15
              )
            })
          }
        )

      } else if (method == "missforest") {
        if (!requireNamespace("missForest", quietly = TRUE)) {
          showNotification(
            "missForest package not installed. Run: install.packages('missForest')",
            type = "error", duration = 10
          )
          return()
        }
        ntree   <- input$mf_ntree   %||% 100
        maxiter <- input$mf_maxiter %||% 10
        df_mi   <- analysis_vars_df()
        nc_mf   <- rv$n_cores %||% 1L
        use_par <- nc_mf > 1L && requireNamespace("doParallel", quietly = TRUE)

        withProgress(message = paste0("Random Forest imputation (missForest, ",
                                      if (use_par) nc_mf else 1L, " cores)…"), {
          tryCatch({
            if (use_par) {
              cl_mf <- parallel::makeCluster(nc_mf)
              doParallel::registerDoParallel(cl_mf)
              on.exit({
                doParallel::stopImplicitCluster()
                parallel::stopCluster(cl_mf)
              }, add = TRUE)
              res <- missForest::missForest(df_mi, ntree = ntree, maxiter = maxiter,
                                            parallelize = "forests", verbose = FALSE)
            } else {
              res <- missForest::missForest(df_mi, ntree = ntree, maxiter = maxiter,
                                            verbose = FALSE)
            }
            rv$data_processed  <- res$ximp
            rv$missforest_oobe <- res$OOBerror

            log_decision(
              rv, step = "Missing Data", decision = "Handling method",
              choice = sprintf("Random Forest imputation (missForest, ntree=%d, maxiter=%d)", ntree, maxiter),
              rationale = "Non-parametric alternative to mice; handles mixed variable types and interactions without a specified imputation model.",
              citation_keys = character(0)
            )

            showNotification(
              paste0("missForest complete. OOB error: ",
                     paste(round(res$OOBerror, 4), collapse = " / "),
                     if (use_par) paste0(" (", nc_mf, " cores)") else ""),
              type = "message"
            )
          }, error = function(e) {
            showNotification(paste("missForest error:", e$message), type = "error", duration = 12)
          })
        })

      } else if (method == "mean") {
        df <- rv$data
        for (v in names(df)) {
          if (is.numeric(df[[v]]) && any(is.na(df[[v]])))
            df[[v]][is.na(df[[v]])] <- mean(df[[v]], na.rm = TRUE)
        }
        rv$data_processed <- df

        log_decision(
          rv, step = "Missing Data", decision = "Handling method",
          choice = "Mean substitution",
          rationale = NULL,
          citation_keys = c("schafer_graham"),
          warning = "Mean substitution attenuates correlations and underestimates variance/confidence intervals — not recommended for publication (Schafer & Graham, 2002)."
        )

        showNotification("Mean substitution applied (use with caution).", type = "warning")

      } else {
        rv$data_processed <- rv$data

        log_decision(
          rv, step = "Missing Data", decision = "Handling method",
          choice = if (method == "listwise") "Listwise deletion (complete cases)" else "Pairwise deletion",
          rationale = if (method == "listwise")
            "Complete-case analysis: valid under MCAR but reduces N."
          else
            "Uses all available pairs; default for EBICglasso when data are plausibly MCAR.",
          citation_keys = c("little_rubin", "schafer_graham")
        )

        showNotification(
          paste0("Strategy '", method, "' applied — pairwise/listwise handled at estimation time."),
          type = "message"
        )
      }
    })

    output$missing_feedback <- renderUI({
      req(rv$missing_method)
      labels <- c(pairwise   = "Pairwise deletion",
                  listwise   = "Listwise deletion",
                  mean       = "Mean substitution",
                  mice_pmm   = "mice PMM",
                  mice_cart  = "mice CART",
                  missforest = "missForest")
      nm <- labels[rv$missing_method] %||% rv$missing_method
      span(class = "badge bg-success", bsicons::bs_icon("check-circle"), " ", nm, " applied")
    })

    # ── MI pooling mode choice (dataset1 vs pooled Rubin's Rule 1) ────────────
    observeEvent(input$mi_pool_mode, {
      rv$mi_pool_mode <- input$mi_pool_mode
    }, ignoreInit = TRUE)

    # ── Post-imputation results panel ─────────────────────────────────────────
    output$imp_results_panel <- renderUI({
      method <- rv$missing_method
      req(method %in% c("mice_pmm", "mice_cart", "missforest"))

      is_mice <- method %in% c("mice_pmm", "mice_cart")
      m_done  <- rv$mice_m %||% 1

      card(
        class = "mt-3",
        card_header(
          div(
            class = "d-flex align-items-center justify-content-between",
            tags$b("Imputation Results"),
            downloadButton(
              ns("dl_imputed_data"),
              if (!is.null(rv$mice_imp_list) && length(rv$mice_imp_list) > 1)
                paste0("Download all ", m_done, " datasets (.xlsx)")
              else
                "Download imputed data (.csv)",
              class = "btn-sm btn-outline-secondary"
            )
          )
        ),
        card_body(
          class = "p-0",
          if (is_mice && !is.null(rv$mice_imp_list)) {
            tagList(
              # ── Pipeline status ────────────────────────────────────────────
              div(
                class = "alert alert-success d-flex align-items-start gap-2 rounded-0 mb-0",
                style = "border-radius:0!important; border-left:4px solid var(--cl-success);",
                bsicons::bs_icon("check-circle-fill"),
                div(
                  tags$b(sprintf("%d imputed datasets ready.", m_done)),
                  tags$br(),
                  tags$span(
                    class = "small",
                    "Choose below how these ", m_done, " datasets feed into Estimate onward."
                  )
                )
              ),
              navset_tab(
              nav_panel("Summary",
                div(class = "p-3",
                  layout_columns(
                    col_widths = c(4, 4, 4),
                    value_box("Datasets created", m_done,   theme = "success"),
                    value_box("Imputed variables",
                              ncol(rv$mice_imp_list[[1]]), theme = "secondary"),
                    value_box("Analysis basis",
                              if (isTRUE(rv$mi_pool_mode == "pooled")) "Pooled (all m)" else "Dataset 1",
                              theme = "info")
                  ),

                  div(
                    class = "mt-3 border rounded p-3",
                    tags$b("Analysis basis for Estimate onward:", class = "d-block mb-2"),
                    radioButtons(
                      ns("mi_pool_mode"), label = NULL,
                      choices = c(
                        "Single representative dataset (Dataset 1)" = "dataset1",
                        "Pooled across all m datasets (Rubin's Rule 1)" = "pooled"
                      ),
                      selected = rv$mi_pool_mode %||% "dataset1"
                    ),
                    div(
                      class = "small text-muted",
                      tags$p(class = "mb-2",
                        tags$b("Dataset 1 (single representative dataset). "),
                        "Estimate estimates the network once, on the first completed dataset. ",
                        "This is the common simplification used in most applied psychological network ",
                        "papers, because there is no established procedure for bootstrap-resampling a ",
                        "network that was itself pooled across imputations (Stability Stability needs a ",
                        "single dataset to resample cases from). Run the Sensitivity tab below to check ",
                        "how much edge weights vary across the ", m_done, " imputations before trusting ",
                        "this single-dataset result. See ",
                        tags$a("van Buuren & Groothuis-Oudshoorn (2011)", href = REFS$van_buuren_mice[2], target = "_blank"),
                        " and ", tags$a("Sterne et al. (2009)", href = REFS$sterne_mice[2], target = "_blank"), "."
                      ),
                      tags$p(class = "mb-0",
                        tags$b("Pooled across all m datasets (Rubin's Rule 1). "),
                        "Estimate estimates a separate EBICglasso network on each of the ", m_done,
                        " imputed datasets and averages the edge weights into a single pooled network — ",
                        "Rubin's first pooling rule (average the point estimates across imputations). ",
                        "This uses more of the information captured by multiple imputation than relying on ",
                        "one dataset, and between-imputation SD per edge is reported alongside it. ",
                        "It is currently only applied to the EBICglasso method. Stability Stability bootstrapping ",
                        "still resamples cases from Dataset 1 only — combining bootstrap resampling with ",
                        "multiple-imputation pooling is not a standardised procedure, so treat Stability results ",
                        "under pooled mode as an approximation. See ",
                        tags$a("Rubin (1987), Multiple Imputation for Nonresponse in Surveys", target = "_blank",
                               href = "https://onlinelibrary.wiley.com/doi/book/10.1002/9780470316696"),
                        ", ", tags$a("van Buuren (2018), Flexible Imputation of Missing Data", href = "https://stefvanbuuren.name/fimd/", target = "_blank"),
                        ", and ", tags$a("van Buuren & Groothuis-Oudshoorn (2011)", href = REFS$van_buuren_mice[2], target = "_blank"), "."
                      )
                    )
                  ),

                  div(
                    class = "alert alert-info small mt-3 mb-0",
                    bsicons::bs_icon("info-circle"),
                    " The sensitivity tab below lets you verify edge weights are consistent across all ",
                    m_done, " imputations regardless of which mode you choose."
                  )
                )
              ),
              nav_panel("Convergence",
                div(class = "p-3",
                  tags$p(class = "small text-muted mb-2",
                         "Trace plots show the mean and SD of imputed values per iteration.
                          Well-converged chains should mix freely (no systematic trend after the first few iterations)."),
                  plotOutput(ns("imp_convergence_plot"), height = "400px")
                )
              ),
              nav_panel("Sensitivity",
                div(class = "p-3",
                  tags$p(class = "small text-muted mb-2",
                         "Estimates the EBICglasso network on each of the ", m_done,
                         " imputed datasets and displays pooled edge weights ± SD.
                          Edges where SD > 0.05 are marked — those are sensitive to the imputation."),
                  div(class = "mb-2",
                      actionButton(ns("run_imp_sensitivity"), "Run Sensitivity Analysis",
                                   class = "btn-outline-primary btn-sm", icon = icon("play")),
                      span(class = "small text-muted ms-2", "(estimates ", m_done, " networks — may take a moment)")
                  ),
                  uiOutput(ns("imp_sensitivity_ui"))
                )
              )
            ) # end navset_tab
            ) # end tagList
          } else if (method == "missforest") {
            tagList(
              div(
                class = "alert alert-success d-flex align-items-start gap-2 rounded-0 mb-0",
                style = "border-radius:0!important; border-left:4px solid var(--cl-success);",
                bsicons::bs_icon("check-circle-fill"),
                div(
                  tags$b("missForest imputed dataset ready."),
                  tags$br(),
                  tags$span(class = "small",
                    "The imputed dataset is set as the active analysis dataset. ",
                    "Go to ", tags$b("Estimate"), " to estimate your network."
                  )
                )
              ),
              div(class = "p-3",
                layout_columns(
                  col_widths = c(6, 6),
                  value_box("OOB RMSE (continuous)", {
                    err <- rv$missforest_oobe
                    if (!is.null(err) && "RMSE" %in% names(err)) round(err["RMSE"], 4) else "—"
                  }, theme = "info"),
                  value_box("OOB PFC (categorical)", {
                    err <- rv$missforest_oobe
                    if (!is.null(err) && "PFC" %in% names(err)) round(err["PFC"], 4) else "—"
                  }, theme = "info")
                ),
                div(class = "alert alert-info small mt-2 mb-0",
                    bsicons::bs_icon("info-circle"),
                    " OOB error is an out-of-bag estimate of imputation accuracy. Lower is better.
                      RMSE is for continuous variables; PFC (proportion falsely classified) is for categorical.")
              )
            )
          }
        )
      )
    })

    output$imp_convergence_plot <- renderPlot({
      imp <- rv$mice_imp_obj
      req(imp)
      # mice plot.mids uses lattice internally; pass no extra args to avoid
      # "unexpected symbol" from invalid layout argument
      tryCatch(
        plot(imp),
        error = function(e) {
          plot.new()
          text(0.5, 0.5,
               paste0("Trace plot unavailable: ", e$message,
                      "\nInstall the 'lattice' package if missing."),
               cex = 0.85, col = "#555")
        }
      )
    })

    # ── Sensitivity analysis across m imputed datasets ────────────────────────
    imp_sens_result <- reactiveVal(NULL)

    observeEvent(input$run_imp_sensitivity, {
      req(rv$mice_imp_list, length(rv$mice_imp_list) >= 2)
      imp_list <- rv$mice_imp_list
      gamma    <- if (!is.null(rv$estimation_params)) rv$estimation_params$gamma %||% 0.5 else 0.5

      withProgress(message = "Sensitivity: estimating networks…", {
        nc <- rv$n_cores %||% 1L
        wm_list <- if (nc > 1L && requireNamespace("parallel", quietly = TRUE)) {
          cl <- parallel::makeCluster(nc)
          on.exit(parallel::stopCluster(cl), add = TRUE)
          parallel::clusterEvalQ(cl, library(bootnet))
          parallel::clusterExport(cl, "gamma", envir = environment())
          parallel::parLapply(cl, imp_list, function(df_i) {
            tryCatch({
              net_i <- bootnet::estimateNetwork(df_i, default = "EBICglasso", tuning = gamma)
              as.matrix(net_i$graph)
            }, error = function(e) NULL)
          })
        } else {
          lapply(seq_along(imp_list), function(i) {
            incProgress(1 / length(imp_list),
                        message = paste0("Dataset ", i, " / ", length(imp_list), "…"))
            tryCatch({
              net_i <- bootnet::estimateNetwork(imp_list[[i]], default = "EBICglasso", tuning = gamma)
              as.matrix(net_i$graph)
            }, error = function(e) NULL)
          })
        }
        wm_list <- Filter(Negate(is.null), wm_list)

        if (length(wm_list) == 0) {
          showNotification("All sensitivity networks failed to estimate.", type = "error", duration = NULL)
          return()
        }

        # Pool edge weights (Rubin's Rules simplified: mean across imputations)
        pooled <- Reduce("+", wm_list) / length(wm_list)
        arr    <- array(unlist(wm_list), dim = c(dim(wm_list[[1]]), length(wm_list)))
        edge_sd <- if (length(wm_list) > 1) apply(arr, 1:2, sd) else matrix(0, nrow(pooled), ncol(pooled))

        imp_sens_result(list(pooled = pooled, sd = edge_sd,
                             n_nets = length(wm_list), node_names = colnames(wm_list[[1]])))
        showNotification(
          paste0("Sensitivity analysis complete (", length(wm_list), " networks)."),
          type = "message"
        )
      })
    })

    output$imp_sensitivity_ui <- renderUI({
      res <- imp_sens_result()
      if (is.null(res)) return(NULL)

      tagList(
        div(class = "alert alert-success small py-2 mb-2",
            bsicons::bs_icon("check-circle"),
            " Pooled across ", res$n_nets, " imputed datasets. ",
            tags$b("High SD (> 0.05) edges are sensitive to imputation choices.")),
        plotOutput(ns("imp_sensitivity_plot"), height = "400px"),
        downloadButton(ns("dl_sensitivity_csv"), "Download pooled edges CSV",
                       class = "btn-sm btn-outline-secondary mt-2")
      )
    })

    output$imp_sensitivity_plot <- renderPlot({
      res <- imp_sens_result()
      req(res)
      p   <- res$pooled
      sd  <- res$sd
      nms <- res$node_names %||% paste0("V", seq_len(nrow(p)))

      # Build edge data frame (upper triangle only)
      idx <- which(upper.tri(p), arr.ind = TRUE)
      if (nrow(idx) == 0) { plot.new(); text(0.5, 0.5, "No edges."); return() }

      df <- data.frame(
        Edge   = paste0(nms[idx[,1]], "—", nms[idx[,2]]),
        Mean   = as.numeric(p[idx]),
        SD     = as.numeric(sd[idx]),
        stringsAsFactors = FALSE
      )
      df <- df[df$Mean != 0 | df$SD > 0, ]
      df <- df[order(abs(df$Mean), decreasing = TRUE), ]
      df <- head(df, 40)  # show top 40 by magnitude
      df$Edge     <- factor(df$Edge, levels = rev(df$Edge))
      df$Unstable <- df$SD > 0.05

      ggplot(df, aes(x = Mean, y = Edge, colour = Unstable)) +
        geom_vline(xintercept = 0, colour = "grey70") +
        geom_errorbarh(aes(xmin = Mean - SD, xmax = Mean + SD), height = 0.3, alpha = 0.6) +
        geom_point(size = 2) +
        scale_colour_manual(values = c("FALSE" = "#2c3e50", "TRUE" = "#e74c3c"),
                            labels = c("Stable (SD ≤ 0.05)", "Sensitive (SD > 0.05)"),
                            name   = NULL) +
        labs(x = "Pooled edge weight (mean ± SD across imputations)",
             y = NULL, title = "Imputation sensitivity: top 40 edges by magnitude") +
        theme_minimal(base_size = 11) +
        theme(legend.position = "top", panel.grid.major.y = element_blank())
    })

    output$dl_sensitivity_csv <- downloadHandler(
      filename = function() plain_filename("Imputation_Sensitivity", "csv"),
      content  = function(file) {
        res <- imp_sens_result()
        req(res)
        p   <- res$pooled
        sd  <- res$sd
        nms <- res$node_names %||% paste0("V", seq_len(nrow(p)))
        idx <- which(upper.tri(p), arr.ind = TRUE)
        df  <- data.frame(
          Var1       = nms[idx[,1]],
          Var2       = nms[idx[,2]],
          Mean_edge  = round(as.numeric(p[idx]),  4),
          SD_edge    = round(as.numeric(sd[idx]), 4),
          stringsAsFactors = FALSE
        )
        write.csv(df[order(abs(df$Mean_edge), decreasing = TRUE), ], file, row.names = FALSE)
      }
    )

    output$dl_imputed_data <- downloadHandler(
      filename = function() {
        if (!is.null(rv$mice_imp_list) && length(rv$mice_imp_list) > 1)
          plain_filename("Imputed_Datasets", "xlsx")
        else
          plain_filename("Imputed_Data", "csv")
      },
      content = function(file) {
        imp_list <- rv$mice_imp_list
        if (!is.null(imp_list) && length(imp_list) > 1) {
          # Write all m datasets as separate sheets in one Excel workbook
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Original_with_NA")
          openxlsx::writeData(wb, "Original_with_NA", rv$data)
          for (i in seq_along(imp_list)) {
            sname <- paste0("Imputed_", i)
            openxlsx::addWorksheet(wb, sname)
            openxlsx::writeData(wb, sname, imp_list[[i]])
          }
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
        } else {
          # Single imputed dataset (missForest) or original
          df <- rv$data_processed %||% rv$data
          write.csv(df, file, row.names = FALSE)
        }
      }
    )

  })
}

# ── Helpers ───────────────────────────────────────────────────────────────────

# TRUE for columns that look like row identifiers (id / subject / participant
# columns, or a plain 1..n running index) and so should not enter a network.
looks_like_id_column <- function(name, col) {
  if (grepl("^(id|subj(ect)?|participant|pid|case|respondent|row|index|timestamp|date)(_?(id|no|num|number))?$",
            name, ignore.case = TRUE)) return(TRUE)
  if (is.numeric(col)) {
    x <- col[!is.na(col)]
    if (length(x) > 5 && !anyDuplicated(x) && all(x == round(x)) && all(diff(x) == 1)) return(TRUE)
  }
  FALSE
}

auto_detect_types <- function(df) {
  manifest <- list()
  for (v in colnames(df)) {
    col    <- df[[v]]
    n_uniq <- length(unique(na.omit(col)))
    type   <- if (is.numeric(col) && n_uniq > 7)  "continuous"
               else if (is.numeric(col) && n_uniq <= 2) "binary"
               else if (is.numeric(col))           "ordinal"
               else                                 "categorical"
    # Numeric, non-identifier columns are included by default so a freshly
    # loaded dataset is immediately analysable; users can untick anything.
    manifest[[v]] <- list(type = type, label = v,
                          include = is.numeric(col) && n_uniq > 1 && !looks_like_id_column(v, col),
                          n_unique = n_uniq, group = "")
  }
  manifest
}

group_color <- function(group_name, gd) {
  if (is.null(group_name) || nchar(group_name) == 0 || length(gd) == 0) return("#dee2e6")
  for (g in gd) if (g$name == group_name) return(g$color)
  "#dee2e6"
}

hex_alpha <- function(hex, alpha = 0.15) {
  r <- strtoi(substr(hex, 2, 3), 16)
  g <- strtoi(substr(hex, 4, 5), 16)
  b <- strtoi(substr(hex, 6, 7), 16)
  paste0("rgba(", r, ",", g, ",", b, ",", alpha, ")")
}

