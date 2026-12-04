#' @include helpers_project_store.R
NULL

# Helper — restoring saved plot/UI settings after a project load
#
# Every analysis-plot module (mod_dag.R, mod_centrality.R, mod_bridge.R,
# mod_predictability.R, mod_visualization.R, mod_comparison.R) already
# mirrors its live sidebar input values into a dedicated rv$<module>_display_
# settings list (originally added so mod_reporting.R's figure bundle /
# the APA docx export reconstruct the exact on-screen plot). Because that
# list lives on rv, it round-trips through both save paths in app.R
# (reactiveValuesToList(rv) for the 5-minute autosave AND the named "Save
# Project" feature — see R/helpers/project_store.R) without any extra work.
#
# What does NOT happen automatically: after a project is loaded, the actual
# Shiny widgets (sliders, colour pickers, sort dropdowns, ...) do not know
# their value changed underneath them — only the derived rv$*_display_
# settings list does. Without pushing the loaded values back onto the real
# inputs, every module's controls (and the plot they drive) silently revert
# to their hardcoded UI defaults on reload, even though the loaded rv$*
# fields hold the real values that were in effect when the project was
# saved. restore_ui_state() is that missing push, called from each module
# server in response to app.R's rv$ui_restore_token (bumped once after
# every successful project/session load — see app.R).

#' Push a saved list of raw Shiny input values back onto their live widgets.
#'
#' @param session The module's Shiny session (the `session` argument inside
#'   `moduleServer(id, function(input, output, session) {...})`).
#' @param ns The module's namespace function (`session$ns` inside that same
#'   callback).
#' @param values A named list of raw input values — typically a loaded
#'   `rv$<module>_display_settings` list. `NULL` or an empty list (nothing
#'   was saved for this module in this particular save file — e.g. an older
#'   save made before a given control existed, or the module was never
#'   opened in the saved session) is a silent no-op.
#' @param spec A named character vector, input id -> widget kind, one of
#'   `"slider"`, `"select"`, `"picker"` (a `shinyWidgets::pickerInput` — NOT
#'   the same widget as `"select"`/`updateSelectInput()`, which does not
#'   work on it), `"radio"`, `"checkbox"`, `"checkboxGroup"`, `"colour"`,
#'   `"numeric"`, `"text"`. Only ids present in BOTH `values`
#'   and `spec` are restored; extra keys in either are silently ignored, so
#'   a save file from an older or newer app version degrades gracefully
#'   instead of erroring (same tolerant-restore philosophy as the per-key
#'   `tryCatch()` already used for rv fields themselves in app.R's project
#'   load/restore-session handlers).
#'
#' @examples
#' \dontrun{
#' # Inside mod_centrality.R's moduleServer():
#' observeEvent(rv$ui_restore_token, {
#'   restore_ui_state(session, ns, rv$centrality_display_settings, list(
#'     sort_by     = "select",
#'     sort_dir    = "radio",
#'     scale_mode  = "radio",
#'     axis_text   = "slider",
#'     line_colour = "colour",
#'     cb_safe     = "checkbox"
#'   ))
#' }, ignoreInit = TRUE)
#' }
restore_ui_state <- function(session, ns, values, spec) {
  if (is.null(values) || length(values) == 0 || length(spec) == 0) return(invisible(NULL))

  for (id in names(spec)) {
    if (is.null(values[[id]])) next
    val     <- values[[id]]
    # NOTE: `session` here is the module's session proxy, which already applies
    # the module namespace to every update*() call. Passing ns(id) would
    # double-namespace ("mod-mod-id") and silently restore nothing.
    full_id <- id

    tryCatch({
      switch(spec[[id]],
        slider        = shiny::updateSliderInput(session, full_id, value = val),
        select        = updateSelectInput(session, full_id, selected = val),
        picker        = shinyWidgets::updatePickerInput(session, full_id, selected = val),
        radio         = updateRadioButtons(session, full_id, selected = val),
        checkbox      = updateCheckboxInput(session, full_id, value = isTRUE(val)),
        checkboxGroup = updateCheckboxGroupInput(session, full_id, selected = val),
        colour        = colourpicker::updateColourInput(session, full_id, value = val),
        numeric       = updateNumericInput(session, full_id, value = val),
        text          = updateTextInput(session, full_id, value = val),
        NULL  # unrecognised kind — skip rather than error
      )
    }, error = function(e) NULL)  # a stale/invalid saved value (e.g. a choice
                                   # that no longer exists) should not block
                                   # restoring every other control
  }
  invisible(NULL)
}
