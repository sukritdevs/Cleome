# Cleome's own functions against values printed in the publications of the packages it wraps, on
# data bundled with those packages. Each block names the source; the numbers are copied from it
# (read 2026-12-24/25). Tolerance: half a unit of the last printed decimal unless noted.

pub <- function(x, value, tol = .0006) {
  x <- unname(as.numeric(x)); expect_length(x, length(value))
  expect_true(all(abs(x - value) <= tol), info = sprintf("got %s, published %s", paste(signif(x, 6), collapse = " "), paste(value, collapse = " ")))
}
HS_FACTORS <- list(visual = paste0("x", 1:3), textual = paste0("x", 4:6), speed = paste0("x", 7:9))

test_that("psychometrics: fit indices against Rosseel (2012, JSS 48(2), p. 15) and Savalei (2018, MBR 53(3), Appendix A)", {
  hs <- lavaan::HolzingerSwineford1939
  f <- psy_fit_indices(lavaan::cfa(psy_cfa_syntax(HS_FACTORS), hs))
  pub(f["chisq"], 85.306); expect_equal(unname(f["df"]), 24)
  pub(f[c("cfi", "tli", "rmsea", "rmsea_lo", "rmsea_hi", "srmr")], c(.931, .896, .092, .071, .114, .065))
  # MLM: the robust indices Savalei recommends (lavaan's cfi.robust / rmsea.robust), not the scaled ones
  r <- psy_fit_indices(lavaan::cfa(psy_cfa_syntax(HS_FACTORS), hs, estimator = "MLM"))
  pub(r[c("cfi", "rmsea", "rmsea_lo", "rmsea_hi")], c(.932, .091, .070, .113))
  pub(r["chisq"], 80.872)
})

test_that("psychometrics: invariance across schools against Hirschfeld & von Brachel (2014, PARE 19(7))", {
  inv <- psy_invariance(lavaan::HolzingerSwineford1939, HS_FACTORS, "school", estimator = "ML")
  t <- inv$table
  expect_equal(t$step, c("Configural", "Metric", "Scalar"))
  pub(t$chisq, c(115.851, 124.044, 164.103)); expect_equal(t$df, c(48, 54, 60))
  pub(t$cfi, c(.923, .921, .882)); pub(t$rmsea, c(.097, .093, .107))
  pub(-t$dCFI[2:3], c(.002, .038), .0011)
})

test_that("relative importance: the lmg metric on swiss against Groemping (2006, JSS 17(1), p. 4)", {
  lmg <- c(Agriculture = .05709122, Examination = .17117303, Education = .26013468, Catholic = .10557015, Infant.Mortality = .11276592)
  wm <- fit_relimp_network(datasets::swiss, structure = "none")   # every other variable as predictor, as in the paper
  pub(wm[names(lmg), "Fertility"], unname(lmg), 1e-6)              # outcomes are columns
  pub(sum(wm[, "Fertility"]), .7067, .0001)                         # in-strength = R2 (70.67% in the paper)
  # Cleome's default restricts predictors to EBICglasso neighbours; in-strength is still each node's R2
  wn <- fit_relimp_network(datasets::swiss)
  nb <- names(which(wn[, "Fertility"] > 0))
  r2 <- summary(stats::lm(stats::reformulate(nb, "Fertility"), datasets::swiss))$r.squared
  pub(sum(wn[, "Fertility"]), r2, 1e-8)
})

test_that("DAG: hill-climbing on learning.test against Scutari (2010, JSS 35(3), pp. 9-12)", {
  # The paper's DAG is [A][C][F][B|A][D|A:C][E|B:F]. A - B is not identified from the data (the paper's
  # gs() leaves it undirected), and bnlearn 5.2 orients it B -> A, so the test compares equivalence
  # classes (CPDAGs) and the skeleton. The paper's BDe score (-24002.36, bnlearn 1.x) is not reproduced by
  # bnlearn 5.2 with either imaginary sample size (iss = 1: -24028.09; iss = 10: -23967.65), so it is not tested.
  lt <- bnlearn::learning.test
  published <- bnlearn::model2network("[A][C][F][B|A][D|A:C][E|B:F]")
  for (fit in list(bnlearn::hc(lt, score = "aic"),
                   { set.seed(2026); bnlearn::hc(lt, score = "aic", restart = 50, perturb = 100) })) {   # Cleome's restart defaults
    expect_true(isTRUE(all.equal(bnlearn::cpdag(fit), bnlearn::cpdag(published))))
    adj <- extract_hc_adjacency(fit, names(lt))
    expect_equal(sum(adj), 5)
    und <- (adj + t(adj)) > 0
    expect_true(all(und[cbind(c("A", "A", "C", "B", "F"), c("B", "D", "D", "E", "E"))]))
    expect_true(all(adj[cbind(c("A", "C", "B", "F"), c("D", "D", "E", "E"))] == 1))   # the compelled arcs
  }
})

test_that("DAG: PC algorithm on gmG as Cleome runs it, against Kalisch et al. (2012, JSS 47(11), p. 3)", {
  e <- new.env(); utils::data("gmG", package = "pcalg", envir = e)
  d <- as.data.frame(e$gmG$x); names(d) <- paste0("V", seq_along(d))
  cm <- suppressWarnings(qgraph::cor_auto(d, verbose = FALSE))     # Cleome's correlation step
  fit <- pcalg::pc(suffStat = list(C = cm, n = nrow(d)), indepTest = pcalg::gaussCItest, alpha = .01,
                   labels = names(d), verbose = FALSE)
  # ida() over the estimated CPDAG reproduces the published set of possible effects of V1 on V6,
  # which holds only if the graph is the published one.
  pub(sort(pcalg::ida(1, 6, stats::cov(d), fit@graph, verbose = FALSE), decreasing = TRUE), c(.75364, .54878), 6e-6)
  adj <- extract_pc_adjacency(fit, names(d))
  expect_equal(dim(adj), c(8L, 8L)); expect_true(all(adj %in% 0:1))
})

test_that("panel networks: psychonetrics' panel model on the LISS summary statistics of Epskamp (2020, Psychometrika)", {
  # Summary statistics from the paper's supplement (osf.io/z5hbs), downloaded at test time, not redistributed.
  f <- file.path(tools::R_user_dir("Cleome", "cache"), "published-data", "LISSSummaryStatistics.RData")
  if (!file.exists(f)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    ok <- tryCatch(utils::download.file("https://osf.io/download/e2uca/", f, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE)
    if (!ok) { unlink(f); skip("LISS summary statistics could not be downloaded") }
  }
  e <- new.env(); load(f, envir = e)
  fit_liss <- function(baseline) {
    m <- withCallingHandlers(psychonetrics::dlvm1(covs = e$covMat, nobs = e$nobs, vars = e$varMat, lambda = e$lambda,
      within_latent = "ggm", within_residual = "chol", between_latent = "ggm", between_residual = "chol",
      latents = e$latents, covtype = "ML", baseline = baseline, verbose = FALSE),
      warning = function(w) if (grepl("'empty'", conditionMessage(w))) invokeRestart("muffleWarning"))
    m <- psychonetrics::runmodel(m, verbose = FALSE)
    m <- psychonetrics::fixpar(m, "lowertri_epsilon_between", "feelgood_myself", "feelgood_myself", verbose = FALSE)
    psychonetrics::runmodel(m, verbose = FALSE)@fitmeasures
  }
  # The paper (psychonetrics 0.4) used the independence baseline: chi2(2118) = 5686.50, RMSEA .024 [.023, .024],
  # CFI = TLI = .97, NFI .95.
  ind <- fit_liss("independence")
  pub(ind$chisq, 5686.50, .1); expect_equal(ind$df, 2118)
  pub(unlist(ind[c("rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "cfi", "tli", "nfi")]), c(.024, .023, .024, .97, .97, .95), .006)
  # The current default baseline (stationary random intercepts), which Cleome's panel GVAR reports, gives a lower CFI:
  # the app says so next to the fit.
  def <- fit_liss("stationary_random_intercept")
  pub(def$chisq, 5686.50, .1); expect_lt(def$cfi, ind$cfi); pub(def$cfi, .95, .006)
})

test_that("confirm a network: Kan et al. (2020, J Intell 8(4), Table 2), WAIS-IV network from the US sample fitted to the Hungarian sample", {
  # The two published correlation matrices from the authors' repository (github.com/kjkan/mcfarland),
  # downloaded at test time, not redistributed. Cleome works on raw data, so data are generated whose sample
  # correlation matrix equals each published one exactly (MASS::mvrnorm, empirical = TRUE).
  get <- function(file) {
    f <- file.path(tools::R_user_dir("Cleome", "cache"), "published-data", file)
    if (!file.exists(f)) {
      dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
      ok <- tryCatch(utils::download.file(paste0("https://raw.githubusercontent.com/KJKan/mcfarland/master/", file), f,
                                          mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE)
      if (!ok) { unlink(f); skip(paste(file, "could not be downloaded")) }
    }
    e <- new.env(); load(f, envir = e); e[[sub("\\.Rdata$", "", file)]]
  }
  us <- get("WAIS_US.Rdata"); hu <- get("WAIS_Hungary.Rdata")
  as_data <- function(R, n) { set.seed(1); d <- as.data.frame(MASS::mvrnorm(n, rep(0, ncol(R)), R, empirical = TRUE)); names(d) <- colnames(R); d }
  adj <- tn_explore_structure(as_data(us, 1800), "pruned")
  expect_equal(sum(adj[upper.tri(adj)] != 0), 53)              # 105 - 52 df in the Hungarian fit
  r <- confirm_network(adj, as_data(hu, 1112))
  pub(r$chisq, 129.96, .006); expect_equal(r$df, 52)
  pub(c(r$cfi, r$tli), c(.99, .99), .006)
  pub(c(r$rmsea, r$rmsea_lo, r$rmsea_hi), c(.037, .029, .045))
})
