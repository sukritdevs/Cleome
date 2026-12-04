#' @include i18n.R
NULL

# English strings — the canonical/fallback language (see R/helpers/i18n.R's
# tr(): every other language falls back to "en" for any key it doesn't have,
# so this file should always be the most complete one).
#
# Keys are grouped by the module that uses them. Only mod_powercalc.R has
# actually been migrated to READ from this registry so far (see that file's
# "i18n" comment) — this is deliberate groundwork/proof-of-concept scope,
# not a claim that every key an eventual full translation would need is
# already listed here.

register_i18n_strings("en", list(
  # ── Power Check tab (R/modules/mod_powercalc.R) ──────────────────────────
  powercalc_title            = "Power / Sample-Size Guidance",
  powercalc_suggest_range    = "Suggest a range",
  powercalc_run_analysis     = "Run Sample-Size Analysis",
  powercalc_plain_intro      = "This step helps you judge, before or after estimating a network, whether your sample size is adequate. Reviewers frequently ask this question, so it is worth checking early.",

  # ── Shared / navbar ───────────────────────────────────────────────────────
  language_switcher_label    = "Language"
))
