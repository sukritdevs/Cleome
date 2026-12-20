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

  # ── Group comparison matrix (R/helpers_group_matrix.R) ────────────────────
  gm_choose       = "Choose what to show",
  gm_difference   = "Difference",
  gm_full         = "Full sample",
  gm_variable     = "Variable",
  gm_not_tested   = "not tested",
  gm_groups_differ = "groups differ",
  gm_key_diff     = "{a} minus {b}.",
  gm_higher_in    = "higher in {g}",
  gm_key_grey     = "Grey = no real difference. Darker = bigger gap.",
  gm_key_boxed    = "Boxed cells differ between {a} and {b}.",
  gm_largest      = "Largest differences:",
  gm_none_differ  = "No pair passes the test.",
  gm_note         = "Click or point at any cell to compare the groups. A difference counts when {test} gives p < {alpha}. {adjust} There are {n} comparisons.",

  # ── Shared / navbar ───────────────────────────────────────────────────────
  language_switcher_label    = "Language"
))
