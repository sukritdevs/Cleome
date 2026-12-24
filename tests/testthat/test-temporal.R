# Networks over time (mlVAR, panel GVAR) and confirmatory network testing.

test_that("long data and panel columns are recognised", {
  d <- data.frame(pid = rep(1:20, each = 10), beep = rep(1:10, 20), mood = sample(1:7, 200, TRUE), stress = rnorm(200))
  g <- tn_guess_long(d)
  expect_equal(g$id, "pid"); expect_equal(g$beep, "beep")
  expect_null(tn_guess_long(data.frame(a = sample(1:5, 50, TRUE), b = rnorm(50))))
  s <- tn_wave_series(c("sleep_t1", "sleep_t2", "sleep_t3", "stress_t3", "stress_t1", "stress_t2", "INT1", "age"))
  expect_equal(names(s), c("sleep", "stress"))
  expect_equal(s$stress, c("stress_t1", "stress_t2", "stress_t3"))
})

test_that("mlVAR recovers a planted lagged effect, oriented from row to column", {
  skip_if_not_installed("mlVAR")
  set.seed(5)
  n <- 60; t <- 60
  rows <- lapply(seq_len(n), function(i) {
    a <- numeric(t); b <- numeric(t); mu <- rnorm(2, 0, .5)
    for (k in 2:t) { a[k] <- .3 * a[k - 1] + rnorm(1); b[k] <- .4 * a[k - 1] + .1 * b[k - 1] + rnorm(1) }
    data.frame(id = i, beep = seq_len(t), a = a + mu[1], b = b + mu[2], c = rnorm(t))
  })
  d <- do.call(rbind, rows)
  r <- fit_mlvar_networks(d, c("a", "b", "c"), "id", "beep", day = "")   # "" = no day column, as the page sends it
  expect_gt(r$temporal["a", "b"], .3)                 # a(t-1) -> b(t)
  expect_lt(abs(r$temporal_all["b", "a"]), .1)        # not the reverse
  expect_equal(r$n_persons, 60)
  top <- tn_top_edges(r$temporal, directed = TRUE, k = 1)
  expect_equal(c(top$From, top$To), c("a", "b"))
  f <- fit_mlvar_networks(d, c("a", "b", "c"), "id", "beep", rule = "and", fdr = TRUE, detrend = TRUE)
  expect_gt(f$temporal["a", "b"], .3)                            # survives FDR control
  expect_equal(f$rule, "and"); expect_true(f$fdr && f$detrend)
  expect_equal(sum(f$temporal != 0 & r$temporal == 0), 0)          # FDR never adds edges
})

test_that("a network's structure fits new data from the same model and not a wrong one", {
  skip_if_not_installed("psychonetrics")
  set.seed(2)
  p <- 6; om <- matrix(0, p, p)
  for (i in 1:(p - 1)) om[i, i + 1] <- om[i + 1, i] <- .3
  sig <- solve(diag(p) - om)
  d <- as.data.frame(MASS::mvrnorm(1200, rep(0, p), sig)); names(d) <- paste0("x", 1:p)
  sp <- tn_split_half(nrow(d))
  expect_length(intersect(sp$explore, sp$confirm), 0)
  right <- (om != 0) * 1; dimnames(right) <- list(names(d), names(d))
  ok <- confirm_network(right, d[sp$confirm, ])
  expect_equal(tn_confirm_verdict(ok), "good")
  expect_equal(ok$edges, 5)
  wrong <- right * 0; wrong[1, 2] <- wrong[2, 1] <- 1
  bad <- confirm_network(wrong, d[sp$confirm, ])
  expect_equal(tn_confirm_verdict(bad), "poor")
  expect_match(tn_fit_text(ok), "^\u03c7\u00b2\\(10\\) = .*CFI = (1\\.000|\\.9[0-9]{2})")
  expect_error(confirm_network(right, d[, 1:3]), "missing")
  # The structure from the exploratory half, both ways; the pruned network finds the planted chain.
  pr <- tn_explore_structure(d[sp$explore, ], "pruned")
  expect_equal(sum(pr[upper.tri(pr)] != 0), 5)
  expect_equal(tn_confirm_verdict(confirm_network(pr, d[sp$confirm, ])), "good")
  expect_true(sum(tn_explore_structure(d[sp$explore, ], "ebicglasso", cor_method = "cor") != 0) > 0)
  dm <- d[sp$confirm, ]; dm[1:20, 1] <- NA                # missing values: FIML
  expect_equal(confirm_network(right, dm)$estimator, "FIML")
})

test_that("the Method section and the replication script describe networks over time and the confirmatory test", {
  rv <- list(analysis_params = list(
    temporal = list(method = "mlvar", vars = c("a", "b"), id = "id", beep = "beep", day = "", temporal_type = "orthogonal",
                    contemporaneous_type = "fixed", alpha = .05),
    confirm = list(source = "split", estimator = "ML", n = 300, n_explore = 300, edges = 5, possible = 15, gamma = .5,
                   cor_method = "cor_auto", vars = paste0("x", 1:6))))
  secs <- methods_sections(rv)
  txt <- paste(vapply(secs, function(s) paste(s$text, collapse = " "), ""), collapse = " ")
  expect_match(txt, "multilevel vector autoregressive model (lag 1; mlVAR package; Epskamp et al., 2018)", fixed = TRUE)
  expect_match(txt, "contemporaneous effects as fixed", fixed = TRUE)
  expect_match(txt, "(n = 300 and n = 300)", fixed = TRUE)
  expect_match(txt, "Kan et al., 2020", fixed = TRUE)
  expect_true(all(c("epskamp_ggm_2018", "kan_2020") %in% methods_reference_keys(secs)))
  s <- build_replication_script(rv)
  expect_match(s, "mlVAR::mlVAR(data, vars = c(\"a\", \"b\"), idvar = \"id\", beepvar = \"beep\"", fixed = TRUE)
  expect_match(txt, "retained when either of its two node-wise tests", fixed = TRUE)
  expect_match(s, "psychonetrics::ggm(cf_data, omega = structure", fixed = TRUE)
  expect_silent(parse(text = s))
  rv$analysis_params$temporal <- list(method = "panelgvar", series = list(s1 = c("s1_t1", "s1_t2", "s1_t3"), s2 = c("s2_t1", "s2_t2", "s2_t3")), prune_alpha = .01)
  expect_match(build_replication_script(rv), "psychonetrics::panelgvar", fixed = TRUE)
  expect_match(paste(unlist(lapply(methods_sections(rv), `[[`, "text")), collapse = " "), "over 3 waves", fixed = TRUE)
})

test_that("the Word report's Method section includes them, with their references", {
  rv <- new.env()
  rv$analysis_params <- list(confirm = list(source = "upload", estimator = "ML", n = 250, edges = 7, possible = 15, file = "b.csv"))
  paras <- build_apa_methods_paragraphs(rv)
  expect_true(any(grepl("independent dataset (N = 250)", paras, fixed = TRUE)))
  expect_true("kan_2020" %in% .apa_cited_keys(paste(paras, collapse = " ")))
})

test_that("the panel GVAR prunes, adds edges back by BIC, and recovers a planted lagged effect", {
  skip_if_not_installed("psychonetrics")
  set.seed(7)
  n <- 800; waves <- 4
  mx <- rnorm(n); my <- .5 * mx + rnorm(n)                    # stable differences between people
  x <- matrix(0, n, waves); y <- x
  x[, 1] <- rnorm(n); y[, 1] <- rnorm(n)
  for (t in 2:waves) { x[, t] <- .3 * x[, t - 1] + rnorm(n); y[, t] <- .2 * y[, t - 1] + .35 * x[, t - 1] + rnorm(n) }
  d <- data.frame(x + mx, y + my); names(d) <- c(paste0("x_t", 1:waves), paste0("y_t", 1:waves))
  r <- fit_panel_networks(d, tn_wave_series(names(d)))
  expect_true(r$stepup)
  expect_gt(r$temporal["x", "y"], .1)                          # x -> y, rows = from
  expect_true(all(c("cfi", "rmsea", "bic") %in% names(r$fit_saturated)))
  rv <- list(analysis_params = list(temporal = list(method = "panelgvar", series = r$series, prune_alpha = .01, stepup = TRUE)))
  expect_match(paste(unlist(lapply(methods_sections(rv), `[[`, "text")), collapse = " "), "step-up search", fixed = TRUE)
  expect_match(build_replication_script(rv), "psychonetrics::stepup(pg", fixed = TRUE)
})

test_that("the trend check flags a variable that drifts within persons", {
  set.seed(9)
  d <- do.call(rbind, lapply(1:30, function(i) data.frame(id = i, beep = 1:40, flat = rnorm(40), drift = 0.08 * (1:40) + rnorm(40))))
  tr <- tn_trend_check(d, c("flat", "drift"), "id", "beep")
  expect_lt(tr[["flat"]], .2); expect_gt(tr[["drift"]], .8)
})
