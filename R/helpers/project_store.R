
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
