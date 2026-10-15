#' @include helpers_result_importance.R
NULL

# ── Named project storage (FUTURE_PLANS.md: "Session/project management") ──
#
# The app already has a single autosave slot (app.R: rv snapshot -> one .rds
# in tempdir(), restorable on next launch — see app.R's "Auto-save" section).
# This adds MULTIPLE, NAMED, user-controlled save slots on top of that
# (distinct mechanism, same underlying idea) so a user working on more than
# one dataset/manuscript at a time can keep them separate, load whichever
# one they need, and not worry about a second dataset silently overwriting
# the single autosave.
#
# Storage layout, under project_store_dir() (one directory per installation,
# NOT per-session like tempdir()/autosave — that's the point, these persist
# across restarts deliberately):
#   <dir>/<slug>.rds    — one file per saved project, holding a plain list
#                         snapshot (same shape as the autosave snapshot:
#                         reactiveValuesToList(rv) with rv$shown_alerts
#                         stripped out — see app.R).
#   <dir>/manifest.rds  — a small data.frame index (Name, Slug, SavedAt,
#                         SizeBytes) read to populate the "saved projects"
#                         list UI WITHOUT opening every (potentially large)
#                         per-project .rds file just to render a table row.
#
# Every function below that touches disk takes an explicit `dir` argument
# (defaulting to project_store_dir() for real app use) rather than hardcoding
# it internally, specifically so tests can point at a tempdir() instead of
# the real, persistent, cross-session user-data directory.

#' The persistent, cross-session directory saved projects live in.
#' tools::R_user_dir() is base R (available since R 4.0, no extra package)
#' and already resolves to the right platform-appropriate location (e.g.
#' %LOCALAPPDATA%/Cleome/data on Windows, ~/.local/share/Cleome on Linux,
#' ~/Library/Application Support/Cleome on macOS) — deliberately NOT
#' tempdir() (which the existing single-slot autosave uses and which is
#' cleared on reboot/varies per R session), since the whole point of named
#' projects is that they survive both.
project_store_dir <- function() {
  dir <- tools::R_user_dir("Cleome", which = "data")
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

#' Turn a user-typed project name into a filesystem-safe slug: lowercase,
#' non-alphanumeric runs collapsed to a single "-", leading/trailing "-"
#' trimmed. Falls back to "project" for a name that's empty or entirely
#' non-alphanumeric (e.g. "!!!") so callers never get an empty filename.
slugify_project_name <- function(name) {
  slug <- tolower(trimws(name %||% ""))
  slug <- gsub("[^a-z0-9]+", "-", slug)
  slug <- gsub("^-+|-+$", "", slug)
  if (nchar(slug) == 0) "project" else slug
}

#' Given a desired base slug and the slugs already in use, return a slug
#' guaranteed not to collide — appending "-2", "-3", ... as needed. Used
#' when saving under a NEW name that happens to slugify to something
#' already taken by a DIFFERENT saved project (e.g. "My Project!" and
#' "My Project?" both slugify to "my-project"). Overwriting a project under
#' its OWN existing name is handled separately in save_project_snapshot()
#' (reuses that project's existing slug rather than going through here).
unique_project_slug <- function(base_slug, existing_slugs) {
  if (!(base_slug %in% existing_slugs)) return(base_slug)
  i <- 2L
  repeat {
    candidate <- paste0(base_slug, "-", i)
    if (!(candidate %in% existing_slugs)) return(candidate)
    i <- i + 1L
  }
}

#' Read the manifest data.frame from `dir`, or an empty one (correct
#' columns, zero rows) if it doesn't exist yet or is unreadable/corrupt.
read_project_manifest <- function(dir) {
  path <- file.path(dir, "manifest.rds")
  empty <- data.frame(Name = character(0), Slug = character(0),
                       SavedAt = as.POSIXct(character(0)), SizeBytes = numeric(0),
                       stringsAsFactors = FALSE)
  if (!file.exists(path)) return(empty)
  tryCatch({
    m <- readRDS(path)
    if (!is.data.frame(m) || !all(c("Name", "Slug", "SavedAt", "SizeBytes") %in% colnames(m))) return(empty)
    m
  }, error = function(e) empty)
}

write_project_manifest <- function(manifest, dir) {
  saveRDS(manifest, file.path(dir, "manifest.rds"))
  invisible(manifest)
}

#' Pure: add-or-replace the row for `slug` in `manifest`, returning the
#' updated data.frame sorted most-recently-saved first. Replacing (rather
#' than appending a duplicate) is what makes re-saving under the same slug
#' an overwrite instead of an ever-growing list of stale entries.
upsert_project_manifest <- function(manifest, slug, name, saved_at, size_bytes) {
  manifest <- manifest[manifest$Slug != slug, , drop = FALSE]
  new_row <- data.frame(Name = name, Slug = slug, SavedAt = saved_at,
                         SizeBytes = size_bytes, stringsAsFactors = FALSE)
  manifest <- rbind(manifest, new_row)
  manifest[order(manifest$SavedAt, decreasing = TRUE), , drop = FALSE]
}

#' Pure: remove the row for `slug`, if present (no-op otherwise).
remove_project_from_manifest <- function(manifest, slug) {
  manifest[manifest$Slug != slug, , drop = FALSE]
}

#' Save a plain-list rv snapshot as a named project. If a project with this
#' exact `name` already exists, OVERWRITES it (reuses its existing slug)
#' rather than creating a second copy — this is the expected "Save" (not
#' "Save As a new copy") behaviour. A genuinely new name gets a fresh,
#' collision-free slug via unique_project_slug().
#' @return list(slug, path) invisibly.
save_project_snapshot <- function(snapshot, name, dir = project_store_dir()) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  manifest <- read_project_manifest(dir)

  existing <- manifest[manifest$Name == name, , drop = FALSE]
  slug <- if (nrow(existing) > 0) {
    existing$Slug[1]
  } else {
    unique_project_slug(slugify_project_name(name), manifest$Slug)
  }

  path <- file.path(dir, paste0(slug, ".rds"))
  saveRDS(snapshot, path)
  size_bytes <- file.info(path)$size

  manifest <- upsert_project_manifest(manifest, slug, name, Sys.time(), size_bytes)
  write_project_manifest(manifest, dir)

  invisible(list(slug = slug, path = path))
}

#' Load a previously saved project's snapshot by slug. Returns NULL (rather
#' than erroring) if the slug isn't found or the file can't be read, so
#' callers can show a friendly notification instead of crashing.
load_project_snapshot <- function(slug, dir = project_store_dir()) {
  path <- file.path(dir, paste0(slug, ".rds"))
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

#' Delete a saved project's .rds file and remove it from the manifest.
#' @return TRUE if a file was actually removed, FALSE if the slug wasn't found.
delete_project <- function(slug, dir = project_store_dir()) {
  path <- file.path(dir, paste0(slug, ".rds"))
  removed <- if (file.exists(path)) unlink(path) == 0 else FALSE

  manifest <- read_project_manifest(dir)
  manifest <- remove_project_from_manifest(manifest, slug)
  write_project_manifest(manifest, dir)

  removed
}

#' The list of saved projects, most-recently-saved first, ready for direct
#' use by a listing UI.
list_saved_projects <- function(dir = project_store_dir()) {
  read_project_manifest(dir)
}


# ── Project files (download / upload) ────────────────────────────────────────
# A project can also be kept outside the app's own store as a single file, so it
# can be backed up, moved to another computer or shared with a collaborator.
# The file is a small R data file (.cleome) holding the same snapshot the store
# saves, wrapped with a format marker and version so a wrong file is recognised.

PROJECT_FILE_FORMAT <- "cleome-project"

#' Wrap a snapshot for writing to a .cleome file.
project_file_wrap <- function(snapshot, name = NULL) {
  list(format = PROJECT_FILE_FORMAT, version = 1L, name = name %||% snapshot$project_name %||% NULL,
       saved_at = Sys.time(), snapshot = snapshot)
}

#' Read a .cleome (or a bare snapshot .rds saved by the app). Returns
#' list(snapshot, name) or list(error = "...").
project_file_read <- function(path) {
  obj <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(obj) || !is.list(obj)) return(list(error = "That file could not be read as a Cleome project."))
  if (identical(obj$format, PROJECT_FILE_FORMAT) && is.list(obj$snapshot))
    return(list(snapshot = obj$snapshot, name = obj$name %||% obj$snapshot$project_name))
  # a bare snapshot (what the app's own store and autosave hold)
  if (!is.null(obj$data) || !is.null(obj$network_object) || !is.null(obj$var_manifest))
    return(list(snapshot = obj, name = obj$project_name))
  list(error = "That file does not look like a Cleome project.")
}
