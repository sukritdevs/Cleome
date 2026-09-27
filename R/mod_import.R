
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

# ── Server ────────────────────────────────────────────────────────────────────

importServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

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

    # After a bulk label paste the text boxes are updated from the server; until
    # they have caught up, a sync must not read their stale values back over the
    # freshly pasted labels.
    label_lock_until <- reactiveVal(0)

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

hex_alpha <- function(hex, alpha = 0.15) {
  r <- strtoi(substr(hex, 2, 3), 16)
  g <- strtoi(substr(hex, 4, 5), 16)
  b <- strtoi(substr(hex, 6, 7), 16)
  paste0("rgba(", r, ",", g, ",", b, ",", alpha, ")")
}


  }
  )
}
