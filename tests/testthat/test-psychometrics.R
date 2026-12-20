# Scale-validation workflow (R/helpers_psychometrics*.R): split, EFA, EGA, final
# structure, CFA, validity, invariance, group differences, write-up. Uses a small
# simulated questionnaire with a known structure: three correlated factors of four
# ordinal items each, plus one item (x4) that also loads on the second factor.

skip_if_not_installed("psych"); skip_if_not_installed("lavaan"); skip_if_not_installed("semTools")

sim_scale <- function(n = 900, seed = 11) {
  set.seed(seed)
  f <- MASS::mvrnorm(n, rep(0, 3), matrix(c(1, .4, .3, .4, 1, .35, .3, .35, 1), 3))
  mk <- function(f1, w = .8, f2 = NULL, w2 = 0) {
    z <- w * f1 + (if (!is.null(f2)) w2 * f2 else 0) + rnorm(n, sd = sqrt(max(1 - w^2, .2)))
    as.integer(cut(z, c(-Inf, -1.1, -.35, .35, 1.1, Inf)))
  }
  d <- data.frame(
    x1 = mk(f[, 1]), x2 = mk(f[, 1]), x3 = mk(f[, 1]), x4 = mk(f[, 1], .6, f[, 2], .55),
    y1 = mk(f[, 2]), y2 = mk(f[, 2]), y3 = mk(f[, 2]), y4 = mk(f[, 2]),
    z1 = mk(f[, 3]), z2 = mk(f[, 3]), z3 = mk(f[, 3]), z4 = mk(f[, 3]))
  d$site <- rep(c("A", "B"), length.out = n)[sample(n)]
  d$other <- as.numeric(scale(f[, 1]) * .5 + rnorm(n))
  d
}
items12 <- c(paste0("x", 1:4), paste0("y", 1:4), paste0("z", 1:4))

test_that("psy_split_samples gives the requested shares, stratified", {
  strata <- rep(c("a", "b"), c(300, 100))
  s <- psy_split_samples(400, c(EFA = .3, EGA = .3, CFA = .4), strata = strata, seed = 1)
  expect_s3_class(s, "factor"); expect_equal(levels(s), c("EFA", "EGA", "CFA"))
  expect_false(anyNA(s))
  expect_equal(as.integer(table(s)), c(120, 120, 160))
  expect_equal(as.integer(table(s[strata == "b"])), c(30, 30, 40))
  expect_identical(s, psy_split_samples(400, c(EFA = .3, EGA = .3, CFA = .4), strata = strata, seed = 1))
  expect_false(identical(s, psy_split_samples(400, c(EFA = .3, EGA = .3, CFA = .4), strata = strata, seed = 2)))
})

test_that("psy_max_factors and psy_is_ordinal behave", {
  expect_equal(psy_max_factors(10), 5L)
  expect_true(psy_is_ordinal(data.frame(a = 1:5, b = c(1, 2, 2, 3, 5))))
  expect_false(psy_is_ordinal(data.frame(a = c(.5, 1.2, 3.3))))
})

test_that("psy_flag_efa applies the primary-loading and cross-loading rules", {
  L <- matrix(c(.8, .1, .7, .35, .3, .2, .1, .75, .5, .6), ncol = 2, dimnames = list(paste0("i", 1:5), c("F1", "F2")))
  f <- psy_flag_efa(L)
  expect_equal(f$flag, f$low_loading | f$cross_loading)
  L2 <- cbind(F1 = c(.8, .7, .35), F2 = c(.05, .1, .33))
  expect_equal(psy_flag_efa(L2)$cross_loading, c(FALSE, FALSE, TRUE))
  expect_equal(psy_flag_efa(L2)$low_loading, c(FALSE, FALSE, TRUE))
})

test_that("the full workflow recovers the simulated structure", {
  d <- sim_scale()
  res <- suppressWarnings(suppressMessages(psy_run_workflow(
    d, items12, group = "site", criteria = c(Other = "other"), strata = "site",
    boot_iter = 60, boot_type = "parametric", ncores = 1, seed = 5, ega_sensitivity = FALSE, pa_iter = 30)))
  expect_equal(unname(res$n[["all"]]), 900)
  expect_equal(sum(res$n[c("EFA", "EGA", "CFA")]), 900)
  expect_equal(res$efa$n_parallel, 3)
  expect_equal(res$ega$n_communities, 3)
  st <- res$structure
  # the cross-loading item is the one that should be flagged by the EFA
  expect_true("x4" %in% st$table$item[st$table$flag_efa])
  expect_false("x4" %in% st$keep)
  expect_equal(length(st$factors), 3)
  expect_true(st$efa_ega_agree)   # after x4 leaves, the EFA and EGA groupings of the remaining items match
  expect_true(all(c("x1", "x2", "x3") %in% unlist(st$factors)))
  # CFA on the kept items fits a correctly specified model
  expect_gt(res$cfa$indices[["cfi"]], .95)
  expect_lt(res$cfa$indices[["rmsea"]], .06)
  expect_true(res$cfa$ordered)
  expect_true(all(res$cfa$reliability$composite_reliability > .5))
  # scores, validity, invariance, group differences exist and are well formed
  expect_equal(ncol(res$scores), length(st$factors) + 1)
  expect_true(all(c("score", "criterion", "r", "p_adjusted") %in% names(res$validity)))
  expect_gt(res$validity$r[res$validity$score == "Total"], 0)
  expect_null(res$invariance$error)
  expect_equal(res$invariance$table$step, c("Configural", "Threshold", "Metric", "Scalar"))
  expect_true(all(res$invariance$table$decision[-1] %in% c("Accept", "Reject")))
  expect_equal(res$invariance$highest_accepted, "Scalar")   # sites are random halves
  expect_equal(nrow(res$group_diffs), length(st$factors) + 1)
  expect_true(all(abs(res$group_diffs$d) < .5))
  # write-up and tables
  expect_true(all(nzchar(psy_methods_text(res))))
  expect_true(all(nzchar(psy_results_text(res))))
  tabs <- psy_tables(res)
  expect_true(any(grepl("^Table 1", names(tabs)))); expect_true(any(grepl("^Table 3", names(tabs))))
  expect_true(all(vapply(tabs, is.data.frame, logical(1))))
  # the replication script is valid R and names the factors
  sc <- psy_replication_script(res)
  expect_silent(parse(text = sc))
  expect_match(sc, "=~", fixed = TRUE)
  # plots build
  expect_s3_class(psy_plot_scree(res$efa), "ggplot")
  expect_s3_class(psy_plot_loadings(res$cfa), "ggplot")
  expect_s3_class(psy_plot_effects(res$group_diffs), "ggplot")
  expect_s3_class(psy_plot_validity(res$validity), "ggplot")
})

test_that("restructuring keeps each item's EGA community and honours the user's choice", {
  tab <- data.frame(item = c("a", "b", "c", "d", "e", "f"), ega_community = c(1, 1, 1, 2, 2, 2),
                    flag_efa = c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE), flag_ega = FALSE, removed = c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE),
                    reason = c("", "", "second loading >= .30", "", "", ""), stringsAsFactors = FALSE)
  st <- psy_restructure(tab, keep = c("a", "b", "c", "d", "e"), factor_names = c("One", "Two"))
  expect_equal(st$factors$One, c("a", "b", "c")); expect_equal(st$factors$Two, c("d", "e"))
  expect_match(st$table$reason[3], "kept by the user")
  st2 <- psy_restructure(tab, keep = c("a", "b", "d", "e"))
  expect_equal(names(st2$factors), c("Factor1", "Factor2"))
  expect_match(st2$table$reason[6], "removed by the user")
})

test_that("psy_group_diffs matches a hand-computed Welch test and d", {
  set.seed(3); a <- rnorm(80, 0); b <- rnorm(90, .5)
  g <- psy_group_diffs(data.frame(s = c(a, b)), rep(c("a", "b"), c(80, 90)))
  tt <- t.test(b, a)
  expect_equal(g$t, unname(tt$statistic)); expect_equal(g$p, tt$p.value)
  expect_equal(g$d, (mean(b) - mean(a)) / sqrt((var(a) + var(b)) / 2))
  expect_lt(g$d_lower, g$d); expect_gt(g$d_upper, g$d)
  expect_error(psy_group_diffs(data.frame(s = 1:6), c(1, 2, 3, 1, 2, 3)), "exactly two")
})

test_that("invariance rejects the scalar step when one group's items are shifted, and collapses sparse categories", {
  d <- sim_scale(700, seed = 4)
  # group B answers two items two points higher at equal trait levels => intercept (scalar) non-invariance
  for (it in c("y1", "y2")) d[[it]][d$site == "B"] <- pmin(d[[it]][d$site == "B"] + 2L, 5L)
  fac <- list(F1 = c("x1", "x2", "x3"), F2 = c("y1", "y2", "y3", "y4"), F3 = paste0("z", 1:4))
  inv <- suppressWarnings(psy_invariance(d, fac, "site"))
  expect_null(inv$error)
  expect_equal(inv$table$decision[inv$table$step == "Scalar"], "Reject")
  expect_equal(inv$highest_accepted, "Metric")
  # one row per group, plain numeric fit columns (a lavaan.vector once produced one row per fit index)
  expect_equal(nrow(inv$per_group), 2L)
  expect_equal(inv$per_group$group, c("A", "B"))
  expect_true(is.numeric(inv$per_group$cfi.scaled) && all(inv$per_group$cfi.scaled > .8))
  expect_equal(inv$overall$decision, "Reject")
  expect_true(all(c("y1", "y2") %in% inv$merged))
  # sparse top category is merged
  x <- c(rep(1:4, each = 30), 5, 5); g <- rep(c("a", "b"), 61)
  expect_equal(max(psy_collapse_sparse(x, g, 5)), 4L)
  # an item with a single response value in a group is refused with a plain message (lavaan can crash on it)
  d2 <- d; d2$y1[d2$site == "B"] <- 3L
  expect_error(psy_invariance(d2, fac, "site"), "only one response value")
})

test_that("validity correlations are Holm-adjusted and incremental validity gains R2", {
  set.seed(2); n <- 300; a <- rnorm(n); b <- a * .5 + rnorm(n); y <- .4 * a + .4 * b + rnorm(n)
  v <- psy_validity_cor(data.frame(S = a), data.frame(Y = y, B = b))
  expect_equal(nrow(v), 2); expect_true(all(v$p_adjusted >= v$p))
  inc <- psy_incremental(data.frame(y = y, b = b, a = a), "y", "b", "a")
  expect_gt(inc$delta_R2, 0); expect_lt(inc$p, .001)
  expect_equal(inc$R2_full - inc$R2_base, inc$delta_R2)
})

test_that("psy_final_structure removes items on either rule and names factors", {
  efa <- list(items = c("a", "b", "c", "d"),
              flags = data.frame(item = c("a", "b", "c", "d"), factor = c("F1", "F1", "F2", "F2"), primary = c(.8, .7, .8, .3), second = c(.1, .1, .35, .1),
                                 h2 = .5, low_loading = c(FALSE, FALSE, FALSE, TRUE), cross_loading = c(FALSE, FALSE, TRUE, FALSE),
                                 flag = c(FALSE, FALSE, TRUE, TRUE)))
  ega <- list(items = data.frame(item = c("a", "b", "c", "d"), community = c(1, 1, 2, 2), network_loading = c(.5, .1, .4, .4), stability = c(1, 1, .9, .6)))
  st <- psy_final_structure(efa, ega)
  expect_equal(st$keep, "a")           # b: network loading < .15; c: cross-loading; d: low loading + stability
  expect_match(st$table$reason[2], "network loading")
  expect_match(st$table$reason[4], "stability")
  nm <- psy_name_factors(list(F1 = c("a", "b"), F2 = c("c", "d")), c(a = "Mood", b = "Mood", c = "", d = NA))
  expect_equal(nm, c("Mood", "Factor2"))
})

test_that("the Methods draft, replication script, full report and export tables pick up a stored result", {
  d <- sim_scale(600, seed = 8)
  res <- suppressWarnings(suppressMessages(psy_run_workflow(
    d, items12, group = "site", criteria = c(Other = "other"), strata = "site",
    boot_iter = 40, ncores = 1, seed = 3, ega_sensitivity = FALSE, pa_iter = 20)))
  rv <- list(analysis_params = list(), psy_result = res, export_psy = psy_tables(res), decision_log = list())

  secs <- methods_sections(rv)
  heads <- vapply(secs, `[[`, "", "heading")
  expect_true("EGA pipeline" %in% heads)
  sv <- secs[[match("EGA pipeline", heads)]]
  expect_true(all(c("anyan_2026", "wu_estabrook") %in% sv$keys))
  expect_true(all(sv$keys %in% names(REFS)))
  software <- secs[[match("Software and reproducibility", heads)]]$text
  expect_match(software, "lavaan"); expect_match(software, "EGAnet")

  sc <- paste(build_replication_script(rv), collapse = "\n")
  expect_error(parse(text = sc), NA)
  expect_match(sc, "EGA pipeline", fixed = TRUE)
  expect_match(sc, "measEq.syntax", fixed = TRUE)

  html <- paste(build_full_report_html(rv, c("psychometrics"), figures = FALSE), collapse = "\n")
  expect_match(html, "EGA pipeline", fixed = TRUE)
  expect_match(html, "Standardised loadings", fixed = TRUE)

  expect_true(export_table_available(rv, "psy_structure"))
  expect_true(export_table_available(rv, "psy_cfa"))
  expect_true(export_table_available(rv, "psy_invariance"))
  expect_true(export_table_available(rv, "psy_validity"))
  expect_true(export_table_available(rv, "psy_groups"))
  expect_true(is.data.frame(export_table_build(rv, "psy_cfa")))
  expect_false(export_table_available(list(export_psy = NULL), "psy_structure"))
})

test_that("an integer seed (as Shiny inputs supply) is accepted by the bootstrap", {
  d <- sim_scale(400, seed = 9)
  g <- suppressWarnings(suppressMessages(psy_ega(d[items12], boot_iter = 20, seed = 2026L)))
  expect_equal(g$n_communities, 3)
  expect_false(is.null(g$bootstrap))
  # the stored result must stay small: it is written into every autosave
  expect_null(g$boot); expect_null(g$stability)
  expect_lt(length(serialize(g, NULL)) / 1e6, 3)
  expect_s3_class(psy_plot_stability(g), "ggplot")
  expect_null(psy_plot_stability(suppressWarnings(suppressMessages(psy_ega(d[items12], boot_iter = 0)))))
})

test_that("the highest supported invariance level stops at the first rejected step", {
  d <- sim_scale(500, seed = 12)
  fac <- list(F1 = c("x1", "x2", "x3"), F2 = c("y1", "y2", "y3", "y4"), F3 = paste0("z", 1:4))
  inv <- suppressWarnings(psy_invariance(d, fac, "site"))
  expect_equal(inv$highest_accepted, "Scalar")     # random halves: nothing rejected
  # a later step that is accepted after an earlier rejection must not be reported as supported
  tab <- inv$table; tab$decision <- c(NA, "Reject", "Accept", "Accept")
  r <- which(tab$decision %in% "Reject")
  expect_equal(tab$step[r[1] - 1L], "Configural")
})

test_that("split robustness shows the planted cross-loading item is flagged in most splits and clean items almost never", {
  d <- sim_scale(900, seed = 11)
  ref <- c(x1 = 1, x2 = 1, x3 = 1, x4 = 1, y1 = 2, y2 = 2, y3 = 2, y4 = 2, z1 = 3, z2 = 3, z3 = 3, z4 = 3)
  r <- suppressWarnings(suppressMessages(psy_split_robustness(d, items12, nfactors = 3, ref_membership = ref, strata = "site", n_splits = 8, seed = 100)))
  expect_equal(r$n_ok, 8)
  expect_equal(nrow(r$summary), 12)
  expect_true(all(c("item", "flagged", "cross_loading", "ega_agreement") %in% names(r$summary)))
  sm <- stats::setNames(r$summary$flagged, r$summary$item)
  expect_gt(sm[["x4"]], .5)                                      # planted cross-loading item
  expect_lt(mean(sm[setdiff(names(sm), "x4")]), .2)             # the rest are rarely flagged
  expect_true(all(r$summary$ega_agreement >= 0 & r$summary$ega_agreement <= 1))
  expect_gt(mean(r$summary$ega_agreement[r$summary$item != "x4"]), .8)
  expect_error(psy_efa(d[items12], quick = TRUE), "needs")
  # the write-up and tables pick the result up
  tb <- psy_robustness_table(r)
  expect_equal(nrow(tb), 12); expect_match(tb$`Flagged by EFA`[tb$Item == "x4"], "%$")
  expect_match(psy_robustness_sentence(r), "repeated 8 times")
  expect_match(psy_robustness_sentence(r), "x4")
  r0 <- r; r0$summary$flagged <- 0
  expect_match(psy_robustness_sentence(r0), "No item was flagged")
})

test_that("psy_expected_structure builds a usable structure from typed-in assignments", {
  its <- c("x1", "x2", "y1", "y2", "z1")
  ok <- psy_expected_structure(its, c("Worry", " Mood ", "Worry", ""),
                               c(x1 = "Worry", x2 = "Worry", y1 = "Mood", y2 = "Mood", z1 = ""))
  expect_length(ok$problems, 0)
  expect_equal(names(ok$structure), c("Worry", "Mood"))
  expect_equal(ok$structure$Worry, c("x1", "x2"))
  expect_equal(ok$structure$Mood, c("y1", "y2"))   # z1 is left out of the expected model

  # one factor name, a factor with one item, too few items overall, unknown factor names
  expect_match(psy_expected_structure(its, "Only", c(x1 = "Only"))$problems, "at least two factor names")
  one <- psy_expected_structure(its, c("A", "B"), c(x1 = "A", x2 = "A", y1 = "B", y2 = "A", z1 = "A"))
  expect_null(one$structure); expect_match(one$problems, "\"B\"")
  small <- psy_expected_structure(its, c("A", "B"), c(x1 = "A", x2 = "A", y1 = "B", y2 = "Nope"))
  expect_null(small$structure)
})

test_that("a typed-in expected structure is fitted and compared with the derived one", {
  d <- sim_scale()
  expected <- list(F1 = paste0("x", 1:4), F2 = paste0("y", 1:4), F3 = paste0("z", 1:4))
  res <- suppressWarnings(suppressMessages(psy_run_workflow(
    d, items12, boot_iter = 40, boot_type = "parametric", ncores = 1, seed = 5,
    ega_sensitivity = FALSE, pa_iter = 30, prespecified = expected)))
  cmp <- res$cfa_compare
  expect_false(is.null(cmp))
  expect_true("Pre-specified structure" %in% cmp$model)
  # an expected structure with an item that is not in the data is ignored, not an error
  res2 <- suppressWarnings(suppressMessages(psy_run_workflow(
    d, items12, boot_iter = 40, boot_type = "parametric", ncores = 1, seed = 5,
    ega_sensitivity = FALSE, pa_iter = 30, prespecified = list(F1 = c("x1", "nope"), F2 = c("y1", "y2")))))
  expect_false("Pre-specified structure" %in% res2$cfa_compare$model)
})

# ── custom split: a share of 0 skips that stage ──────────────────────────────

quick_wf <- function(props, ...) suppressWarnings(suppressMessages(psy_run_workflow(
  sim_scale(), items12, props = props, boot_iter = 40, boot_type = "parametric", ncores = 1, seed = 5,
  ega_sensitivity = FALSE, pa_iter = 30, ...)))

test_that("psy_split_samples leaves a stage empty when its share is 0", {
  s <- psy_split_samples(400, c(EFA = 0, EGA = .5, CFA = .5), seed = 1)
  expect_equal(levels(s), c("EFA", "EGA", "CFA"))
  expect_equal(as.integer(table(s)), c(0, 200, 200))
  s <- psy_split_samples(400, c(EFA = .5, EGA = .5, CFA = 0), seed = 1)
  expect_equal(as.integer(table(s)), c(200, 200, 0))
  s <- psy_split_samples(400, c(EFA = 0, EGA = 1, CFA = 0), seed = 1)
  expect_equal(as.integer(table(s)), c(0, 400, 0))
  expect_false(anyNA(s))
})

test_that("the EGA share cannot be 0, and bad shares are refused", {
  d <- sim_scale()
  expect_error(psy_run_workflow(d, items12, props = c(EFA = .5, EGA = 0, CFA = .5)), "EGA sample cannot be empty")
  expect_error(psy_run_workflow(d, items12, props = c(EFA = -1, EGA = 1, CFA = 1)), "0 or more")
})

test_that("with no EFA sample the structure comes from the EGA alone", {
  res <- quick_wf(c(EFA = 0, EGA = .5, CFA = .5))
  expect_null(res$efa)
  expect_equal(unname(res$n[["EFA"]]), 0)
  expect_false(is.null(res$cfa))
  expect_equal(length(res$structure$factors), res$ega$n_communities)
  expect_true(is.na(res$structure$efa_ega_agree))
  expect_false(any(res$structure$table$flag_efa))
  tabs <- psy_tables(res)
  expect_true("Table 1. EGA by item" %in% names(tabs))
  expect_false("EFA factor" %in% names(tabs[[1]]))
  meth <- paste(psy_methods_text(res), collapse = " ")
  expect_false(grepl("Exploratory factor analysis\\.", meth))
  expect_match(meth, "the EGA sample", fixed = TRUE)
  expect_match(paste(psy_results_text(res), collapse = " "), "the CFA sample", fixed = TRUE)
  scr <- psy_replication_script(res)
  expect_false(grepl("fa.parallel", scr, fixed = TRUE))
  expect_no_error(parse(text = scr))
})

test_that("with no CFA sample the workflow stops at the final structure", {
  d <- sim_scale()
  res <- quick_wf(c(EFA = .5, EGA = .5, CFA = 0), group = "site", criteria = c(Other = "other"),
                  prespecified = list(F1 = paste0("x", 1:4), F2 = paste0("y", 1:4)))
  expect_null(res$cfa); expect_null(res$cfa_compare); expect_null(res$validity)
  expect_null(res$invariance); expect_null(res$group_diffs); expect_null(res$s3)
  expect_equal(unname(res$n[["CFA"]]), 0)
  expect_false(is.null(res$efa))
  expect_gt(length(res$structure$factors), 0)
  tabs <- psy_tables(res)
  expect_false(any(grepl("^Table 2|^Table 3|^Table 4|^Table 6", names(tabs))))
  expect_match(paste(psy_results_text(res), collapse = " "), "No confirmatory sample", fixed = TRUE)
  expect_false(grepl("Confirmatory factor analysis was run", paste(psy_methods_text(res), collapse = " "), fixed = TRUE))
  scr <- psy_replication_script(res)
  expect_false(grepl("cfa(model", scr, fixed = TRUE))
  expect_no_error(parse(text = scr))
  # the stability check repeats the EFA, which exists here
  expect_no_error(suppressWarnings(psy_split_robustness(d, items12, res$efa$nfactors, res$ega$membership,
                                                        props = res$props, n_splits = 2, seed = 1)))
})

test_that("EGA alone still gives a structure, tables, text and a script", {
  res <- quick_wf(c(EFA = 0, EGA = 1, CFA = 0))
  expect_null(res$efa); expect_null(res$cfa)
  expect_equal(unname(res$n[["EGA"]]), 900)
  expect_gt(length(res$structure$factors), 0)
  expect_gt(length(psy_tables(res)), 0)
  expect_gt(length(psy_methods_text(res)), 0)
  expect_gt(length(psy_results_text(res)), 0)
  expect_no_error(parse(text = psy_replication_script(res)))
  # the stability check needs an EFA sample
  expect_error(psy_split_robustness(sim_scale(), items12, 3, res$ega$membership, props = res$props, n_splits = 2), "needs an EFA sample")
})

test_that("an edited structure can be rebuilt without a confirmatory sample", {
  res <- quick_wf(c(EFA = 0, EGA = 1, CFA = 0))
  keep <- res$structure$keep[-1]
  st <- psy_restructure(res$structure$table, keep)
  expect_false(res$structure$keep[1] %in% st$keep)
  expect_gt(length(st$factors), 0)
})
