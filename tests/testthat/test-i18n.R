# Unit tests for R/helpers/i18n.R — the internationalisation groundwork
# (FUTURE_PLANS.md: "Internationalisation"). Only mod_powercalc.R has
# actually been migrated to use this so far (deliberate proof-of-concept
# scope — see i18n.R's header comment); these tests exercise the
# translation/registry mechanism itself, which is what any future module
# migration would build on.

test_that("tr() looks up a registered key in the requested language", {
  register_i18n_strings("en", list(test_hello = "Hello"))
  register_i18n_strings("es", list(test_hello = "Hola"))

  expect_equal(tr("test_hello", lang = "en"), "Hello")
  expect_equal(tr("test_hello", lang = "es"), "Hola")
})

test_that("tr() falls back to English when the requested language is missing the key", {
  register_i18n_strings("en", list(test_only_in_english = "English only"))
  # A language that exists (has OTHER keys) but not this one
  register_i18n_strings("fr", list(test_hello = "Bonjour"))

  expect_equal(tr("test_only_in_english", lang = "fr"), "English only")
})

test_that("tr() falls back to the raw key when it exists in no language at all", {
  expect_equal(tr("totally_unregistered_key_zzz"), "totally_unregistered_key_zzz")
})

test_that("tr() interpolates extra arguments via sprintf()", {
  register_i18n_strings("en", list(test_greeting = "Hello, %s! You have %d items."))
  expect_equal(tr("test_greeting", "Ada", 3L, lang = "en"), "Hello, Ada! You have 3 items.")
})

test_that("register_i18n_strings() merges new keys instead of replacing the whole table", {
  register_i18n_strings("en", list(test_key_a = "A"))
  register_i18n_strings("en", list(test_key_b = "B"))

  expect_equal(tr("test_key_a", lang = "en"), "A")
  expect_equal(tr("test_key_b", lang = "en"), "B")
})

test_that("available_i18n_languages() reflects every language with at least one registered string", {
  register_i18n_strings("en", list(test_avail = "x"))
  register_i18n_strings("de", list(test_avail = "y"))
  expect_true(all(c("en", "de") %in% available_i18n_languages()))
})

test_that("translator(rv) reads rv$app_language live, reflecting a language switch without being recreated", {
  register_i18n_strings("en", list(test_switch = "English text"))
  register_i18n_strings("es", list(test_switch = "Texto en español"))

  rv <- new.env()
  rv$app_language <- "en"
  t_ <- translator(rv)
  expect_equal(t_("test_switch"), "English text")

  rv$app_language <- "es"  # simulates the navbar language selector changing rv$app_language
  expect_equal(t_("test_switch"), "Texto en español")  # same closure, no need to recreate it
})

test_that("translator(rv) defaults to English when rv$app_language is unset", {
  register_i18n_strings("en", list(test_default = "Default English"))
  rv <- new.env()  # app_language never set
  t_ <- translator(rv)
  expect_equal(t_("test_default"), "Default English")
})
