#' @include i18n_strings_en.R
NULL

# Spanish strings — PROOF OF CONCEPT ONLY.
#
# This file exists to prove the i18n plumbing in R/helpers/i18n.R actually
# works end to end (switching the navbar language selector really does
# change on-screen text), not as a finished translation. The strings below
# have NOT been reviewed by a native Spanish speaker or a professional
# translator — treat them as a placeholder demonstrating where a real
# translation would go, and have someone fluent review/replace them before
# relying on this for real Spanish-speaking users. Only mirrors the keys
# mod_powercalc.R actually reads (see R/i18n/strings_en.R's own comment on
# migration scope) — any key not listed here silently falls back to English
# via tr()'s fallback chain, which is expected and fine.

register_i18n_strings("es", list(
  powercalc_title            = "Orientación sobre Potencia / Tamaño de Muestra",
  powercalc_suggest_range    = "Sugerir un rango",
  powercalc_run_analysis     = "Ejecutar Análisis de Tamaño de Muestra",
  powercalc_plain_intro      = "Esta herramienta ayuda a juzgar si el tamaño de muestra planeado (o ya recolectado) es adecuado para un análisis de redes, antes de tomarse la molestia de ejecutar uno.",

  # ── Matriz de comparación de grupos (R/helpers_group_matrix.R) ────────────
  gm_choose       = "Elija qué mostrar",
  gm_difference   = "Diferencia",
  gm_full         = "Muestra completa",
  gm_variable     = "Variable",
  gm_not_tested   = "no evaluada",
  gm_groups_differ = "los grupos difieren",
  gm_key_diff     = "{a} menos {b}.",
  gm_higher_in    = "mayor en {g}",
  gm_key_grey     = "Gris = sin diferencia real. Más oscuro = mayor diferencia.",
  gm_key_boxed    = "Las celdas con borde difieren entre {a} y {b}.",
  gm_largest      = "Mayores diferencias:",
  gm_none_differ  = "Ningún par supera la prueba.",
  gm_note         = "Haga clic o señale cualquier celda para comparar los grupos. Una diferencia cuenta cuando {test} da p < {alpha}. {adjust} Hay {n} comparaciones.",

  language_switcher_label    = "Idioma"
))
