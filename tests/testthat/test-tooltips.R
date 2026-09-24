# Guards the "a tooltip for every control" requirement (R/helpers/tooltips.R).
# Statically scans every module for inputs/buttons created with ns("<id>") and
# fails if any has neither an exact dictionary entry nor a pattern rule.

collect_control_ids <- function() {
  files <- list.files(file.path(project_root(), "R/modules"), full.names = TRUE, pattern = "[.]R$")
  fn_ok <- "Input$|Buttons?$|Group$|Switch|Picker|^actionButton$|^actionLink$|^downloadButton$|colourInput|slider_tip|checkbox|radio|select|numeric|text|Range"
  ids <- character()
  walk <- function(e) {
    if (is.call(e)) {
      fn <- tryCatch(as.character(e[[1]])[length(as.character(e[[1]]))], error = function(x) "")
      if (length(e) >= 2 && is.call(e[[2]]) && identical(as.character(e[[2]][[1]]), "ns") &&
          is.character(e[[2]][[2]]) && grepl(fn_ok, fn, ignore.case = TRUE) && !grepl("Output$", fn)) {
        ids <<- c(ids, e[[2]][[2]])
      }
      for (x in as.list(e)) if (!missing(x)) walk(x)
    }
  }
  for (f in files) for (e in parse(f, keep.source = FALSE)) walk(e)
  unique(ids)
}

has_tooltip <- function(id) {
  id %in% names(TOOLTIPS) ||
    any(vapply(TOOLTIP_PATTERNS, function(p) grepl(p$pattern, id), logical(1)))
}

test_that("every static control has a tooltip", {
  ids <- collect_control_ids()
  expect_gt(length(ids), 200)
  missing <- ids[!vapply(ids, has_tooltip, logical(1))]
  expect_equal(missing, character(0), info = paste("Add to R/helpers/tooltips.R:", paste(missing, collapse = ", ")))
})

test_that("tooltip texts are non-empty, single strings without HTML", {
  expect_true(all(nzchar(TOOLTIPS)))
  expect_false(any(grepl("<[a-z]+", TOOLTIPS)))
  expect_equal(anyDuplicated(names(TOOLTIPS)), 0L)
})

test_that("tooltip payload is valid JSON with nav entries", {
  parsed <- jsonlite::fromJSON(tooltip_payload(), simplifyVector = FALSE)
  expect_true(all(c("exact", "patterns", "tabs", "nav") %in% names(parsed)))
  expect_equal(length(parsed$nav), length(NAV_ITEMS))
})
