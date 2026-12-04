#' @include helpers_ui_state.R
NULL

# ── Internationalisation (i18n) groundwork ─────────────────────────────────
# (FUTURE_PLANS.md: "Internationalisation. All UI text, info panels, and
# generated report prose are English-only. A translation layer would require
# externalising strings, which is a larger structural change given how much
# text currently lives inline in each module's UI function.")
#
# This is deliberately GROUNDWORK, not a full translation of the app: the
# infrastructure below is real and working, but only ONE module
# (mod_powercalc.R — see its "i18n" comment block) has actually been migrated
# to use it, as a proof of concept. Migrating the rest of the app's ~11
# modules' worth of inline UI text is the "larger structural change" the
# FUTURE_PLANS.md entry itself calls out, and is intentionally left for
# incremental follow-up work (see CONTRIBUTING.md's "Internationalising a
# module" section) rather than attempted in one pass here.
#
# Design:
#   - Strings live in per-language registries (R/i18n/strings_en.R,
#     strings_es.R, ...), each calling register_i18n_strings(lang, list(...))
#     at the top level. Adding a new language is "add a new
#     R/i18n/strings_xx.R file" — no changes needed here or to tr() itself.
#   - tr(key, ..., lang) looks up `key` in that language's registry, falling
#     back to English, then to the raw key itself, so a missing translation
#     degrades to readable (if English) text rather than a blank string or
#     an error — the same "never silently break" instinct as this app's
#     optional-package pattern.
#   - `...` args are passed through sprintf() for simple interpolation
#     (e.g. tr("n_pairs_compared", n) with a template of "%d pairs compared").
#   - translator(rv) returns a closure bound to the CURRENT session's
#     rv$app_language, for ergonomic repeated use inside one module's
#     renderUI/renderUI-adjacent code: `t_ <- translator(rv); t_("some_key")`.
#
# IMPORTANT constraint this groundwork does NOT (and structurally cannot)
# get around: a Shiny module's <name>UI(id) function is called ONCE, at app
# startup, to build the static `ui` object shared by every user session — it
# has no access to `rv` (which is per-session) and therefore cannot react to
# a per-session language switch. Only content built inside a renderUI() (or
# other per-session reactive context) can actually change language when the
# user switches it. This is why mod_powercalc.R's proof-of-concept moved its
# previously-static h4() title into a uiOutput()/renderUI() pair — see that
# file's comment for the concrete before/after. Any future module
# migration needs the same treatment for whatever static text it wants to
# make translatable.

.i18n_env <- new.env(parent = emptyenv())
.i18n_env$strings <- list()

#' Register (or extend) a language's string table. Calling this again for a
#' language already registered MERGES the new keys in via utils::modifyList()
#' rather than replacing the whole table — so, e.g., R/i18n/strings_en.R and
#' a later, separately-loaded module-specific string file for the same
#' language can both contribute keys without one clobbering the other.
register_i18n_strings <- function(lang, strings) {
  .i18n_env$strings[[lang]] <- utils::modifyList(.i18n_env$strings[[lang]] %||% list(), strings)
  invisible(NULL)
}

#' Language codes with at least one registered string.
available_i18n_languages <- function() names(.i18n_env$strings)

#' Translate `key` into `lang`, falling back to English and then to the raw
#' key itself if no translation is registered. Extra `...` arguments are
#' passed through sprintf() against the resolved template, so a template
#' like "Estimated %d edges" can be called as tr("n_edges", 12).
tr <- function(key, ..., lang = "en") {
  dict    <- .i18n_env$strings[[lang]] %||% list()
  en_dict <- .i18n_env$strings[["en"]] %||% list()
  template <- dict[[key]] %||% en_dict[[key]] %||% key

  args <- list(...)
  if (length(args) > 0) {
    tryCatch(do.call(sprintf, c(list(template), args)), error = function(e) template)
  } else {
    template
  }
}

#' Return a translator closure bound to `rv`'s CURRENT app_language at call
#' time (not at translator()-creation time), so a single `t_ <- translator(rv)`
#' at the top of a renderUI() block always reflects whatever language is
#' selected when that block actually re-renders, including a language switch
#' that happens after t_ was created but before it's called again on a
#' subsequent render.
translator <- function(rv) {
  function(key, ...) tr(key, ..., lang = rv$app_language %||% "en")
}
