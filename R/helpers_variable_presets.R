#' @include helpers_full_report.R
NULL

# ── Variable Preset helpers ─────────────────────────────────────────────────
# A "variable preset" is a named, reusable subset of variables/columns that
# can be saved once (Step 1 — Import) and quickly reloaded from Estimation,
# Comparison, and any future module that needs a variable subset (e.g. a DAG
# module or batch-run mode), instead of re-picking variables from scratch
# on every run.
#
# Presets live in rv$variable_presets — a named list where the list NAMES
# are the preset display names, and each element is:
#   list(variables = c("GAD1", "GAD2", ...), description = "optional string")
# There is deliberately no redundant "name" field inside each entry — the
# list name IS the preset name.

# ── Save (create or overwrite) a preset ─────────────────────────────────────
save_variable_preset <- function(rv, name, variables, description = NULL) {
  name <- trimws(name %||% "")
  if (nchar(name) == 0) {
    stop("Preset name must not be empty.")
  }
  variables <- unique(variables)
  if (length(variables) == 0) {
    stop("Preset must contain at least one variable.")
  }
  description <- trimws(description %||% "")
  if (nchar(description) == 0) description <- NULL

  presets         <- rv$variable_presets %||% list()
  presets[[name]] <- list(variables = variables, description = description)
  rv$variable_presets <- presets

  invisible(NULL)
}

# ── Delete a preset ──────────────────────────────────────────────────────────
delete_variable_preset <- function(rv, name) {
  presets <- rv$variable_presets %||% list()
  presets[[name]] <- NULL
  rv$variable_presets <- presets

  invisible(NULL)
}

# ── Choices vector for selectInput()/pickerInput() ──────────────────────────
# names = display label ("Anxiety items (7 vars)"), values = raw preset name.
preset_choices <- function(rv) {
  presets <- rv$variable_presets %||% list()
  if (length(presets) == 0) {
    return(setNames(character(0), character(0)))
  }
  nms    <- names(presets)
  labels <- vapply(nms, function(nm) {
    n_vars <- length(presets[[nm]]$variables %||% character(0))
    sprintf("%s (%d var%s)", nm, n_vars, if (n_vars == 1) "" else "s")
  }, character(1))
  setNames(nms, labels)
}

# ── Resolve a preset's variables, optionally intersected with what's
#    actually available in the currently loaded dataset. If variables were
#    dropped because they're no longer available, they are reported via the
#    "dropped" attribute so calling code can warn the user. ──────────────────
resolve_preset_variables <- function(rv, preset_name, available_vars = NULL) {
  presets <- rv$variable_presets %||% list()
  preset  <- presets[[preset_name]]

  if (is.null(preset)) {
    result <- character(0)
    attr(result, "dropped") <- character(0)
    return(result)
  }

  vars <- preset$variables %||% character(0)

  if (!is.null(available_vars)) {
    kept    <- intersect(vars, available_vars)
    dropped <- setdiff(vars, available_vars)
    attr(kept, "dropped") <- dropped
    return(kept)
  }

  attr(vars, "dropped") <- character(0)
  vars
}
