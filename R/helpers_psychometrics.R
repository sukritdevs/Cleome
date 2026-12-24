#' @include helpers_decision_log.R
NULL

# Psychometrics: a staged scale-validation workflow that combines latent-variable
# and network methods (Anyan, Strand, Hjemdal & Nordahl, 2026, Methods in
# Psychology 14, 100259):
#
#   split -> EFA (sample 1) -> EGA + bootstrap EGA (sample 2) -> final structure
#         -> CFA with WLSMV (sample 3) -> validity -> measurement invariance
#         -> group differences
#
# Everything here is plain functions (data in, lists / data frames out) so the
# Shiny module stays thin and every step can be tested without a session.
# Packages used beyond Cleome's core: psych, lavaan, semTools (all in Suggests,
# checked with psy_require()).

PSY_RULES <- list(
  primary_min   = .40,   # primary loading below this flags an item
  cross_max     = .30,   # a second loading at or above this flags an item
  stability_min = .75,   # EGA item stability below this flags an item
  netload_min   = .15,   # network loading below this flags an item ("small" effect)
  dcfi          = -.005, # invariance step rejected when dCFI <= this ...
  drmsea        = .010   # ... and dRMSEA >= this (Chen, 2007; Anyan et al., 2026)
)

#' Stop with a plain message if a needed package is missing.
psy_require <- function(pkgs = c("psych", "lavaan", "semTools")) {
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) stop("Install the package", if (length(miss) > 1) "s", " ", paste(miss, collapse = ", "),
                         " to use this analysis: install.packages(c(",
                         paste0('"', miss, '"', collapse = ", "), "))", call. = FALSE)
  invisible(TRUE)
}

#' TRUE when every column looks ordinal (few distinct whole-number values).
psy_is_ordinal <- function(x, max_cat = 8L) {
  all(vapply(as.data.frame(x), function(v) {
    u <- unique(stats::na.omit(v)); length(u) <= max_cat && all(u == round(u))
  }, logical(1)))
}

# ── 1. Split ─────────────────────────────────────────────────────────────────

#' Random split into the three stages. Stratified when `strata` is given.
#' @param props named numeric, proportions for EFA / EGA / CFA (renormalised to sum to 1)
#' @return factor of length `n` with levels EFA, EGA, CFA
psy_split_samples <- function(n, props = c(EFA = .30, EGA = .30, CFA = .40), strata = NULL, seed = 2026) {
  props <- props / sum(props)
  set.seed(seed)
  out <- rep(NA_character_, n)
  groups <- if (is.null(strata)) list(seq_len(n)) else split(seq_len(n), as.character(strata), drop = TRUE)
  for (idx in groups) {
    idx <- idx[sample.int(length(idx))]
    cuts <- round(cumsum(props) * length(idx)); cuts[length(cuts)] <- length(idx)
    from <- 1L
    for (k in seq_along(props)) {
      if (cuts[k] >= from) out[idx[from:cuts[k]]] <- names(props)[k]
      from <- cuts[k] + 1L
    }
  }
  factor(out, levels = names(props))
}

# ── 2. Exploratory factor analysis ──────────────────────────────────────────

#' Largest number of factors that still leaves positive degrees of freedom.
psy_max_factors <- function(p) {
  k <- 1L
  while (k + 1L < p && ((p - (k + 1L))^2 - (p + (k + 1L))) / 2 > 0) k <- k + 1L
  k
}

#' Exploratory factor analysis the way Anyan et al. ran it: weighted least squares
#' on polychoric correlations, promax rotation, number of factors from parallel
#' analysis unless given.
#'
#' @param x data frame of item scores (complete cases are used)
#' @param nfactors NULL (use parallel analysis) or an integer
#' @param corr "auto" (polychoric if all items look ordinal), "poly" or "pearson"
#' @param quick skip parallel analysis and the fit-by-number-of-factors table (needs `nfactors`); used when the EFA is repeated many times
psy_efa <- function(x, nfactors = NULL, corr = c("auto", "poly", "pearson"), n_iter = 200L, seed = 2026, quick = FALSE) {
  psy_require("psych")
  corr <- match.arg(corr)
  x <- as.data.frame(x[stats::complete.cases(x), , drop = FALSE])
  p <- ncol(x); n <- nrow(x)
  if (p < 4) stop("EFA needs at least four items.", call. = FALSE)
  if (n < 3 * p) warning("The sample is small for an EFA (fewer than 3 people per item).", call. = FALSE)
  use_poly <- switch(corr, auto = psy_is_ordinal(x), poly = TRUE, pearson = FALSE)
  R <- if (use_poly) psych::polychoric(x)$rho else stats::cor(x)
  set.seed(seed)
  kmo  <- psych::KMO(R)
  bart <- psych::cortest.bartlett(R, n = n)
  eig  <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  kmax <- psy_max_factors(p)
  if (quick && is.null(nfactors)) stop("`quick` needs `nfactors`.", call. = FALSE)
  pa <- if (quick) list(nfact = NA_integer_, fa.values = rep(NA_real_, p), fa.sim = rep(NA_real_, p))
        else suppressWarnings(suppressMessages(psych::fa.parallel(x, cor = if (use_poly) "poly" else "cor", fa = "fa", fm = "wls", n.iter = n_iter, plot = FALSE)))
  ks <- if (quick) min(as.integer(nfactors), kmax) else seq_len(kmax)
  fits <- stats::setNames(lapply(ks, function(k) suppressWarnings(psych::fa(
    R, nfactors = k, n.obs = n, fm = "wls", rotate = if (k > 1) "promax" else "none"))), ks)
  one <- function(v) if (length(v) >= 1 && is.finite(v[1])) as.numeric(v[1]) else NA_real_
  fit_tab <- data.frame(
    factors = ks, chisq = vapply(fits, function(f) one(f$STATISTIC), 0),
    df = vapply(fits, function(f) one(f$dof), 0), RMSEA = vapply(fits, function(f) one(f$RMSEA[1]), 0),
    TLI = vapply(fits, function(f) one(f$TLI), 0), RMSR = vapply(fits, function(f) one(f$rms), 0))
  n_pa <- if (quick) NA_integer_ else max(1L, as.integer(pa$nfact %||% 1L))
  k <- as.integer(nfactors %||% min(n_pa, kmax))
  fin <- fits[[as.character(min(k, kmax))]]
  L <- unclass(fin$loadings)[colnames(x), , drop = FALSE]
  colnames(L) <- paste0("F", seq_len(ncol(L)))
  list(n = n, items = colnames(x), correlation = if (use_poly) "polychoric" else "Pearson",
       kmo = unname(kmo$MSA), kmo_items = kmo$MSAi,
       bartlett = list(chisq = unname(bart$chisq), df = unname(bart$df), p = unname(bart$p.value)),
       eigenvalues = eig, n_kaiser = sum(eig > 1), n_parallel = n_pa,
       parallel = list(observed = pa$fa.values, simulated = pa$fa.sim),
       smc_mean = mean(psych::smc(R)), fit_by_k = fit_tab, nfactors = k,
       loadings = L, h2 = stats::setNames(fin$communality[colnames(x)], colnames(x)),
       phi = if (!is.null(fin$Phi)) { ph <- fin$Phi; dimnames(ph) <- list(colnames(L), colnames(L)); ph } else NULL,
       flags = psy_flag_efa(L, fin$communality[colnames(x)]))
}

#' One row per item: primary and second loading, and the paper's two exclusion rules.
psy_flag_efa <- function(L, h2 = NULL, primary_min = PSY_RULES$primary_min, cross_max = PSY_RULES$cross_max) {
  A <- abs(as.matrix(L))
  if (is.null(rownames(A))) rownames(A) <- paste0("item", seq_len(nrow(A)))
  if (is.null(colnames(A))) colnames(A) <- paste0("F", seq_len(ncol(A)))
  top <- apply(A, 1, which.max)
  mx  <- apply(A, 1, max)
  sec <- if (ncol(A) > 1) apply(A, 1, function(r) sort(r, decreasing = TRUE)[2]) else rep(0, nrow(A))
  data.frame(item = rownames(A), factor = colnames(A)[top], primary = mx, second = sec,
             h2 = if (is.null(h2)) NA_real_ else as.numeric(h2),
             low_loading = mx < primary_min, cross_loading = sec >= cross_max,
             flag = mx < primary_min | sec >= cross_max, stringsAsFactors = FALSE, row.names = NULL)
}

# ── 3. Exploratory graph analysis ────────────────────────────────────────────

#' EGA with an optional bootstrap, summarised the way Anyan et al. report it:
#' item stability, structural consistency, median number of dimensions and network loadings.
#'
#' @param model "glasso" (EBICglasso) or "TMFG"
#' @param algorithm "walktrap" or "louvain"
#' @param boot_type "parametric" (the paper) or "resampling" (what Cleome's Communities page runs)
psy_ega <- function(x, model = c("glasso", "TMFG"), algorithm = c("walktrap", "louvain"),
                    boot_iter = 500L, boot_type = c("parametric", "resampling"), ncores = 1L, seed = 2026) {
  model <- match.arg(model); algorithm <- match.arg(algorithm); boot_type <- match.arg(boot_type)
  seed <- as.numeric(seed)   # EGAnet's compiled code rejects an integer seed (Shiny inputs arrive as integers)
  x <- as.data.frame(x[stats::complete.cases(x), , drop = FALSE])
  ega <- EGAnet::EGA(x, model = model, algorithm = algorithm, plot.EGA = FALSE, verbose = FALSE)
  wc <- ega$wc[colnames(x)]
  nl <- EGAnet::net.loads(ega)$std
  nl <- nl[colnames(x), , drop = FALSE]
  own <- vapply(seq_along(wc), function(i) nl[i, which(colnames(nl) == as.character(wc[i]))[1]], 0)
  boot <- ds <- NULL
  items <- data.frame(item = colnames(x), community = as.integer(wc), network_loading = own,
                      stability = NA_real_, stringsAsFactors = FALSE, row.names = NULL)
  dims <- data.frame(community = sort(unique(as.integer(wc))), items = as.integer(table(wc)[as.character(sort(unique(as.integer(wc))))]),
                     structural_consistency = NA_real_, stringsAsFactors = FALSE)
  med <- NULL
  if (boot_iter > 0) {
    boot <- EGAnet::bootEGA(x, iter = as.integer(boot_iter), model = model, algorithm = algorithm, type = boot_type,
                            ncores = as.integer(ncores), seed = seed, verbose = FALSE)
    ds <- EGAnet::dimensionStability(boot, IS.plot = FALSE)
    st <- ds$item.stability$item.stability$empirical.dimensions
    items$stability <- as.numeric(st[colnames(x)])
    sc <- ds$dimension.stability$structural.consistency
    dims$structural_consistency <- as.numeric(sc[as.character(dims$community)])
    st_tab <- boot$summary.table
    med <- list(median = st_tab$median.dim, se = st_tab$SE.dim, lower = st_tab$Lower.CI, upper = st_tab$Upper.CI,
                frequency = boot$frequency)
  }
  list(n = nrow(x), model = model, algorithm = algorithm, boot_type = if (boot_iter > 0) boot_type else NA_character_,
       boot_iter = as.integer(boot_iter), n_communities = length(unique(wc)), membership = stats::setNames(as.integer(wc), colnames(x)),
       # the bootstrap object and EGAnet's plots are deliberately not kept: they run to tens of MB and would be
       # written into every autosave. Everything shown is in `items`, `dimensions`, `bootstrap`; plots are redrawn.
       items = items, dimensions = dims, bootstrap = med, ega = ega, net_loadings = nl)
}

# ── 4. Final structure ────────────────────────────────────────────────────────

#' Combine the EFA and EGA into one item-to-factor structure.
#'
#' An item leaves when the EFA flags it (low primary or cross-loading), or when
#' the EGA gives it stability below `stability_min` or a network loading below
#' `netload_min` (Anyan et al.). The factors are the EGA communities of the
#' remaining items; `names` optionally names them.
psy_final_structure <- function(efa, ega, factor_names = NULL, rules = PSY_RULES) {
  ei <- ega$items
  it <- if (!is.null(efa)) efa$items else ei$item
  ei <- ei[match(it, ei$item), ]
  # without an EFA sample no item can be flagged by the EFA: the EGA alone decides
  ef <- if (!is.null(efa)) efa$flags[match(it, efa$flags$item), ] else
    data.frame(item = it, factor = NA_character_, primary = NA_real_, second = NA_real_, h2 = NA_real_,
               low_loading = FALSE, cross_loading = FALSE, flag = FALSE, stringsAsFactors = FALSE)
  stab_bad <- !is.na(ei$stability) & ei$stability < rules$stability_min
  nl_bad   <- !is.na(ei$network_loading) & ei$network_loading < rules$netload_min
  tab <- data.frame(item = it, efa_factor = ef$factor, efa_primary = ef$primary, efa_second = ef$second, h2 = ef$h2,
                    ega_community = ei$community, ega_stability = ei$stability, ega_network_loading = ei$network_loading,
                    flag_efa = ef$flag, flag_ega = stab_bad | nl_bad, stringsAsFactors = FALSE)
  tab$removed <- tab$flag_efa | tab$flag_ega
  tab$reason <- ifelse(!tab$removed, "",
    paste0(ifelse(ef$low_loading, "primary loading < .40; ", ""), ifelse(ef$cross_loading, "second loading >= .30; ", ""),
           ifelse(stab_bad, "EGA stability < .75; ", ""), ifelse(nl_bad, "network loading < .15; ", "")))
  tab$reason <- sub("; $", "", tab$reason)
  keep <- tab$item[!tab$removed]
  comm <- split(keep, tab$ega_community[!tab$removed])
  nm <- factor_names
  if (is.null(nm) || length(nm) != length(comm)) nm <- paste0("Factor", seq_along(comm))
  names(comm) <- make.unique(as.character(nm))
  # does the EFA agree with the EGA on the items that remain? (NA when there was no EFA)
  agree <- NA
  if (!is.null(efa)) {
    efa_part <- split(keep, tab$efa_factor[!tab$removed])
    key <- function(l) sort(unname(vapply(l, function(v) paste(sort(v), collapse = "|"), "")))
    agree <- identical(key(comm), key(efa_part))
  }
  list(table = tab, keep = keep, factors = comm, efa_ega_agree = agree)
}

#' Name each community after the variable group (from the Import page) most of its items belong to.
psy_name_factors <- function(community_items, item_groups) {
  nm <- vapply(community_items, function(v) {
    g <- item_groups[v]; g <- g[!is.na(g) & nzchar(g)]
    if (length(g)) names(which.max(table(g))) else NA_character_
  }, "")
  nm[is.na(nm)] <- paste0("Factor", which(is.na(nm)))
  make.unique(nm)
}

#' Rebuild the final structure from a hand-edited set of kept items. Each item keeps its
#' EGA community; `factor_names` (in community order) rename the factors.
psy_restructure <- function(tab, keep, factor_names = NULL) {
  tab$removed <- !(tab$item %in% keep)
  tab$reason <- ifelse(tab$removed & !nzchar(tab$reason), "removed by the user", tab$reason)
  tab$reason[!tab$removed] <- ifelse(tab$flag_efa[!tab$removed] | tab$flag_ega[!tab$removed], "kept by the user although flagged", "")
  keep <- tab$item[!tab$removed]
  comm <- split(keep, tab$ega_community[match(keep, tab$item)])
  nm <- factor_names
  if (is.null(nm) || length(nm) != length(comm)) nm <- paste0("Factor", seq_along(comm))
  names(comm) <- make.unique(as.character(nm))
  list(table = tab, keep = keep, factors = comm, efa_ega_agree = NA)
}

# ── 5. Confirmatory factor analysis ──────────────────────────────────────────

#' lavaan model syntax from a named list of items per factor.
psy_cfa_syntax <- function(factors) {
  paste(vapply(names(factors), function(f) sprintf("%s =~ %s", f, paste(factors[[f]], collapse = " + ")), ""), collapse = "\n")
}

PSY_FIT_MEASURES <- c("chisq.scaled", "df.scaled", "pvalue.scaled", "srmr", "rmsea.robust", "rmsea.ci.lower.robust",
                      "rmsea.ci.upper.robust", "cfi.robust", "tli.robust")

#' Good fit can come from overfitting: every free parameter improves fit, so a model can fit this
#' sample's noise (Preacher, 2006). Signs: chi-square below its df (TLI above 1), so few df that the
#' model can hardly misfit, fewer than about 5 people per free parameter (Bentler & Chou, 1987), and
#' changes made after seeing the data (MacCallum et al., 1992). One sentence for the result panels.
overfit_note <- function(chisq, df, tli, npar = NA, nobs = NA) {
  if (isTRUE(df == 0)) return("Overfitting: with 0 degrees of freedom the model reproduces the data exactly, so its fit cannot show anything (Preacher, 2006).")
  s <- character(0)
  if (isTRUE(tli > 1) || isTRUE(chisq < df)) s <- c(s, "chi-square is below its degrees of freedom (TLI above 1), so the model fits better than even a correct model should")
  if (isTRUE(df > 0 && df <= 5)) s <- c(s, sprintf("with only %d degree%s of freedom the model can hardly fit badly", as.integer(df), if (df == 1) "" else "s"))
  if (isTRUE(npar > 0 && nobs / npar < 5)) s <- c(s, sprintf("there are %.1f people per free parameter (fewer than 5; Bentler & Chou, 1987)", nobs / npar))
  if (!length(s)) return("Overfitting: no sign of it (TLI is not above 1, and there are enough degrees of freedom and people per parameter). Fit still cannot show the model is right: a model with more free parameters fits any data better, so compare it with simpler alternatives (Preacher, 2006).")
  paste0("Possible overfitting: ", paste(s, collapse = "; "), ". Prefer the simpler model when fit is similar, report changes made after seeing the data, and confirm in new data (Preacher, 2006; MacCallum et al., 1992).")
}

#' Fit indices of one lavaan fit. RMSEA, CFI and TLI: lavaan's robust versions first (MLR: Brosseau-Liard
#' & Savalei; WLSMV: Savalei, 2021), which keep the population values the usual cutoffs refer to; the
#' "scaled" versions plug the robust chi-square into the normal-theory formula and flatter fit as
#' non-normality grows or items become coarser (Savalei, 2018, 2021). Then scaled, then plain (ML).
psy_fm <- function(fit) {
  m <- tryCatch(lavaan::fitMeasures(fit), error = function(e) numeric(0))
  pick <- function(...) { for (nm in c(...)) if (nm %in% names(m) && is.finite(m[[nm]])) return(unname(m[[nm]])); NA_real_ }
  c(chisq = pick("chisq.scaled", "chisq"), df = pick("df.scaled", "df"), pvalue = pick("pvalue.scaled", "pvalue"),
    srmr = pick("srmr"),
    rmsea = pick("rmsea.robust", "rmsea.scaled", "rmsea"),
    rmsea_lo = pick("rmsea.ci.lower.robust", "rmsea.ci.lower.scaled", "rmsea.ci.lower"),
    rmsea_hi = pick("rmsea.ci.upper.robust", "rmsea.ci.upper.scaled", "rmsea.ci.upper"),
    cfi = pick("cfi.robust", "cfi.scaled", "cfi"), tli = pick("tli.robust", "tli.scaled", "tli"))
}

#' CFA with WLSMV on ordinal items (the default) or MLR on continuous ones.
#' Latent names must not equal a column name, so data are reduced to the items.
psy_cfa_fit <- function(data, factors, ordered = NULL) {
  psy_require("lavaan")
  its <- unique(unlist(factors))
  d <- as.data.frame(data[, its, drop = FALSE])
  ordered <- ordered %||% psy_is_ordinal(d)
  fit <- if (ordered) lavaan::cfa(psy_cfa_syntax(factors), data = d, ordered = its, estimator = "WLSMV", std.lv = TRUE)
         else lavaan::cfa(psy_cfa_syntax(factors), data = d, estimator = "MLR", std.lv = TRUE)
  attr(fit, "psy_ordered") <- ordered
  fit
}

#' Fit indices as one named vector, whatever the estimator.
psy_fit_indices <- function(fit) {
  f <- psy_fm(fit)
  c(chisq = f[["chisq"]], df = f[["df"]], p = f[["pvalue"]], srmr = f[["srmr"]], rmsea = f[["rmsea"]],
    rmsea_lo = f[["rmsea_lo"]], rmsea_hi = f[["rmsea_hi"]], cfi = f[["cfi"]], tli = f[["tli"]])
}

#' Full CFA summary: fit, standardised loadings, R2, factor correlations and
#' reliability / validity indices (alpha, composite reliability, AVE, MSV).
psy_cfa <- function(data, factors, ordered = NULL) {
  fit <- psy_cfa_fit(data, factors, ordered)
  if (!lavaan::lavInspect(fit, "converged")) warning("The CFA did not converge; treat these numbers with caution.", call. = FALSE)
  ss <- lavaan::standardizedSolution(fit)
  ld <- ss[ss$op == "=~", c("lhs", "rhs", "est.std", "se", "pvalue")]
  names(ld) <- c("factor", "item", "loading", "se", "p")
  r2 <- lavaan::lavInspect(fit, "rsquare")
  ld$r2 <- as.numeric(r2[ld$item])
  phi <- if (length(factors) > 1) lavaan::lavInspect(fit, "cor.lv") else NULL
  rel <- do.call(rbind, lapply(names(factors), function(f) {
    v <- factors[[f]]; lam <- ld$loading[ld$factor == f]
    a <- if (length(v) > 1) suppressWarnings(psych::alpha(as.data.frame(data[, v, drop = FALSE]), warnings = FALSE, check.keys = FALSE)$total$raw_alpha) else NA_real_
    data.frame(factor = f, items = length(v), alpha = a, composite_reliability = sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2)),
               AVE = mean(lam^2),
               MSV = if (!is.null(phi)) max(phi[f, setdiff(rownames(phi), f)]^2) else NA_real_, stringsAsFactors = FALSE)
  }))
  rel$discriminant_ok <- is.na(rel$MSV) | rel$AVE > rel$MSV
  list(fit = fit, indices = psy_fit_indices(fit), loadings = ld, factor_cor = phi, reliability = rel,
       n = lavaan::lavInspect(fit, "nobs"), ordered = isTRUE(attr(fit, "psy_ordered")), syntax = psy_cfa_syntax(factors))
}

#' Compare candidate models (named list of `factors` lists) on the same people.
psy_cfa_compare <- function(data, models, ordered = NULL) {
  out <- lapply(names(models), function(nm) {
    r <- tryCatch(psy_fit_indices(psy_cfa_fit(data, models[[nm]], ordered)), error = function(e) NULL)
    if (is.null(r)) return(NULL)
    data.frame(model = nm, items = length(unique(unlist(models[[nm]]))), factors = length(models[[nm]]), t(r), row.names = NULL)
  })
  do.call(rbind, Filter(Negate(is.null), out))
}

# ── 6. Scores and validity ───────────────────────────────────────────────────

#' Item-mean scores for each factor and the total over the kept items.
psy_scores <- function(data, factors, total_name = "Total") {
  out <- data.frame(row.names = seq_len(nrow(data)))
  for (f in names(factors)) out[[f]] <- rowMeans(data[, factors[[f]], drop = FALSE])
  out[[total_name]] <- rowMeans(data[, unique(unlist(factors)), drop = FALSE])
  out
}

#' Correlate scores with criterion variables (Spearman by default), Holm-corrected across all tests.
psy_validity_cor <- function(scores, criteria, method = c("spearman", "pearson"), adjust = "holm") {
  method <- match.arg(method)
  res <- do.call(rbind, lapply(names(scores), function(s) do.call(rbind, lapply(names(criteria), function(cn) {
    ok <- stats::complete.cases(scores[[s]], criteria[[cn]]); n <- sum(ok)
    if (n < 5) return(NULL)
    ct <- suppressWarnings(stats::cor.test(scores[[s]][ok], criteria[[cn]][ok], method = method, exact = FALSE))
    rho <- unname(ct$estimate); z <- atanh(rho); se <- if (method == "spearman") 1.06 / sqrt(n - 3) else 1 / sqrt(n - 3)
    data.frame(score = s, criterion = cn, n = n, r = rho, lower = tanh(z - 1.96 * se), upper = tanh(z + 1.96 * se),
               p = ct$p.value, stringsAsFactors = FALSE)
  }))))
  if (is.null(res)) return(NULL)
  res$p_adjusted <- stats::p.adjust(res$p, adjust)
  res
}

#' Hierarchical regression on standardised scores: R2 gained when `add` joins `base` in predicting `outcome`.
psy_incremental <- function(data, outcome, base, add) {
  dd <- data[stats::complete.cases(data[, c(outcome, base, add), drop = FALSE]), c(outcome, base, add), drop = FALSE]
  dd[] <- lapply(dd, function(v) as.numeric(scale(v)))
  bq <- function(v) paste0("`", v, "`")
  f0 <- stats::reformulate(bq(base), response = bq(outcome)); f1 <- stats::reformulate(bq(c(base, add)), response = bq(outcome))
  m0 <- stats::lm(f0, dd); m1 <- stats::lm(f1, dd)
  a <- stats::anova(m0, m1); cf <- summary(m1)$coefficients
  data.frame(outcome = outcome, base = paste(base, collapse = " + "), added = paste(add, collapse = " + "), n = nrow(dd),
             R2_base = summary(m0)$r.squared, R2_full = summary(m1)$r.squared,
             delta_R2 = summary(m1)$r.squared - summary(m0)$r.squared,
             beta = cf[nrow(cf), 1], t = cf[nrow(cf), 3], F = a$F[2], df1 = a$Df[2], df2 = a$Res.Df[2], p = a$`Pr(>F)`[2],
             stringsAsFactors = FALSE)
}

# ── 7. Measurement invariance ────────────────────────────────────────────────

#' Merge sparse end categories so that every group has the same ordered categories.
psy_collapse_sparse <- function(x, g, min_n = 5L) {
  x <- as.integer(x)
  repeat {
    cats <- sort(unique(x)); tb <- table(factor(x, cats), g)
    lo <- min(tb[1, ]); hi <- min(tb[length(cats), ])
    if (length(cats) < 3 || (lo >= min_n && hi >= min_n)) break
    if (lo < min_n && (hi >= min_n || sum(tb[1, ]) <= sum(tb[length(cats), ]))) x[x == cats[1]] <- cats[2]
    else x[x == cats[length(cats)]] <- cats[length(cats) - 1]
  }
  x
}

#' Invariance across the levels of `group`: configural -> thresholds -> metric
#' (thresholds + loadings) -> scalar (+ intercepts), Wu & Estabrook (2016) for
#' ordinal items. A step is rejected when dCFI <= -.005 and dRMSEA >= .010.
#'
#' Note for interpretation: in the threshold-only model latent means are fixed to 0
#' and variances to 1 in every group, so a large true mean difference can appear as
#' threshold misfit.
psy_invariance <- function(data, factors, group, min_n = 5L, rules = PSY_RULES, estimator = NULL) {
  psy_require(c("lavaan", "semTools"))
  its <- unique(unlist(factors))
  d <- data[!is.na(data[[group]]), c(its, group), drop = FALSE]
  d$grp <- droplevels(factor(d[[group]])); d[[group]] <- NULL
  if (nlevels(d$grp) < 2) stop("The grouping variable needs at least two groups with data.", call. = FALSE)
  ordered <- psy_is_ordinal(d[its])
  # lavaan can crash on an item that has a single response value in a group, so stop with a plain message first
  for (i in its) for (g in levels(d$grp)) {
    if (length(unique(stats::na.omit(d[[i]][d$grp == g]))) < 2L)
      stop(sprintf("Item %s has only one response value in group %s, so invariance cannot be estimated. Drop the item or merge the group with another.", i, g), call. = FALSE)
    if (sum(d$grp == g) < 3L * length(its) / 2) warning(sprintf("Group %s is small (n = %d) for this model.", g, sum(d$grp == g)), call. = FALSE)
  }
  before <- vapply(its, function(i) length(unique(d[[i]])), 1L)
  if (ordered) for (i in its) d[[i]] <- psy_collapse_sparse(d[[i]], d$grp, min_n)
  merged <- its[vapply(its, function(i) length(unique(d[[i]])), 1L) < before]
  model <- psy_cfa_syntax(factors)
  # estimator: NULL keeps the defaults (WLSMV for ordinal items, MLR otherwise).
  est <- estimator %||% (if (ordered) "WLSMV" else "MLR")
  fm <- c("chisq", "df", "rmsea", "rmsea_lo", "rmsea_hi", "cfi", "tli")
  fit_row <- function(f) {
    v <- if (is.null(f)) rep(NA_real_, length(fm)) else psy_fm(f)[fm]
    stats::setNames(as.list(unname(v)), fm)
  }
  per <- do.call(rbind, lapply(levels(d$grp), function(g) {
    f <- tryCatch(lavaan::cfa(model, d[d$grp == g, , drop = FALSE], ordered = if (ordered) its else FALSE, estimator = est, std.lv = TRUE),
                  error = function(e) NULL)
    data.frame(group = g, n = sum(d$grp == g), fit_row(f), check.names = FALSE, stringsAsFactors = FALSE)
  }))
  steps <- list(Configural = "configural", Threshold = "thresholds", Metric = c("thresholds", "loadings"),
                Scalar = c("thresholds", "loadings", "intercepts"))
  if (!ordered) steps <- list(Configural = "configural", Metric = "loadings", Scalar = c("loadings", "intercepts"))
  fits <- tryCatch(lapply(steps, function(ge) {
    syn <- semTools::measEq.syntax(configural.model = model, data = d, ordered = if (ordered) its else NULL,
                                   parameterization = if (ordered) "theta" else "delta", ID.fac = "std.lv",
                                   ID.cat = "Wu.Estabrook.2016", group = "grp",
                                   group.equal = if (identical(ge, "configural")) "" else ge)
    lavaan::cfa(as.character(syn), data = d, group = "grp", ordered = if (ordered) its else FALSE,
                estimator = est, parameterization = if (ordered) "theta" else "delta")
  }), error = function(e) e)
  if (inherits(fits, "error")) return(list(error = conditionMessage(fits), per_group = per, merged = merged, n_per_group = table(d$grp)))
  tab <- data.frame(step = names(steps), t(vapply(fits, function(f) psy_fm(f)[fm], stats::setNames(numeric(length(fm)), fm))), row.names = NULL)
  tab$compared_with <- c(NA, names(steps)[-length(steps)])
  tab$ddf   <- c(NA, diff(tab$df))
  tab$dCFI  <- c(NA, diff(tab$cfi))
  tab$dRMSEA <- c(NA, diff(tab$rmsea))
  tab$decision <- ifelse(is.na(tab$dCFI), NA, ifelse(tab$dCFI <= rules$dcfi & tab$dRMSEA >= rules$drmsea, "Reject", "Accept"))
  last <- nrow(tab)
  ov_cfi <- tab$cfi[last] - tab$cfi[1]; ov_rm <- tab$rmsea[last] - tab$rmsea[1]
  overall <- data.frame(dCFI = ov_cfi, dRMSEA = ov_rm, ddf = tab$df[last] - tab$df[1],
                        decision = if (ov_cfi <= rules$dcfi && ov_rm >= rules$drmsea) "Reject" else "Accept")
  list(table = tab, overall = overall, per_group = per, merged = merged, n_per_group = table(d$grp), ordered = ordered,
       # the highest level reached before the first rejected step (later steps are judged against a rejected model)
       highest_accepted = { r <- which(tab$decision %in% "Reject"); if (length(r)) tab$step[r[1] - 1L] else tab$step[nrow(tab)] })
}

# ── 8. Group differences ─────────────────────────────────────────────────────

#' Welch t-tests and Cohen's d (average-SD version, with 95% CI) for each score
#' across the two levels of `group`. Holm-adjusted across scores.
psy_group_diffs <- function(scores, group, adjust = "holm") {
  g <- droplevels(factor(group)); if (nlevels(g) != 2) stop("Group differences need exactly two groups.", call. = FALSE)
  lv <- levels(g)
  res <- do.call(rbind, lapply(names(scores), function(s) {
    x1 <- scores[[s]][g == lv[1] & !is.na(g)]; x2 <- scores[[s]][g == lv[2] & !is.na(g)]
    x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
    tt <- stats::t.test(x2, x1)
    sdp <- sqrt((stats::var(x1) + stats::var(x2)) / 2); d <- (mean(x2) - mean(x1)) / sdp
    se <- sqrt((length(x1) + length(x2)) / (length(x1) * length(x2)) + d^2 / (2 * (length(x1) + length(x2))))
    data.frame(score = s, group1 = lv[1], group2 = lv[2], n1 = length(x1), n2 = length(x2), mean1 = mean(x1), sd1 = stats::sd(x1),
               mean2 = mean(x2), sd2 = stats::sd(x2), diff = mean(x2) - mean(x1), t = unname(tt$statistic), df = unname(tt$parameter),
               p = tt$p.value, d = d, d_lower = d - 1.96 * se, d_upper = d + 1.96 * se, stringsAsFactors = FALSE)
  }))
  res$p_adjusted <- stats::p.adjust(res$p, adjust)
  res
}

# ── 8b. How stable are the item decisions across random splits? ──────────────

#' Repeat the split, the EFA and the EGA (without bootstrap) under many seeds and report,
#' for every item, how often the EFA flags it, how often it is flagged for a cross-loading,
#' and how closely the EGA grouping of its neighbours matches the main solution (0-1).
#' A removal that depends on one lucky or unlucky split will show up here.
#'
#' @param ref_membership named integer vector of the main EGA solution (item -> community)
#' @param nfactors number of EFA factors (the main run's choice)
psy_split_robustness <- function(data, items, nfactors, ref_membership, props = c(EFA = .30, EGA = .30, CFA = .40), strata = NULL,
                                 n_splits = 30L, seed = 1L, progress = NULL) {
  if (props[["EFA"]] <= 0) stop("The stability check repeats the EFA, so it needs an EFA sample (a share above 0).", call. = FALSE)
  data <- as.data.frame(data[stats::complete.cases(data[, items, drop = FALSE]), , drop = FALSE])
  rows <- lapply(seq_len(n_splits), function(i) {
    if (is.function(progress)) progress(i, n_splits)
    sp <- psy_split_samples(nrow(data), props, strata = if (is.null(strata)) NULL else data[[strata]], seed = as.numeric(seed) + i)
    e <- tryCatch(psy_efa(data[sp == "EFA", items, drop = FALSE], nfactors = nfactors, quick = TRUE), error = function(e) NULL)
    g <- tryCatch(suppressWarnings(suppressMessages(psy_ega(data[sp == "EGA", items, drop = FALSE], boot_iter = 0))), error = function(e) NULL)
    if (is.null(e) || is.null(g)) return(NULL)
    # compare the EGA partition with the main one regardless of how communities are numbered
    # agreement of an item's group-mates with the main solution (Jaccard, 1 = identical): one stray item then
    # lowers its neighbours' agreement only a little, instead of making them all "different"
    same <- vapply(items, function(it) {
      a <- setdiff(names(ref_membership)[ref_membership == ref_membership[[it]]], it)
      b <- setdiff(names(g$membership)[g$membership == g$membership[[it]]], it)
      if (length(a) == 0 && length(b) == 0) 1 else length(intersect(a, b)) / length(union(a, b))
    }, numeric(1))
    data.frame(split = i, item = items, efa_flag = e$flags$flag, efa_cross = e$flags$cross_loading, efa_low = e$flags$low_loading,
               second = e$flags$second, primary = e$flags$primary, ega_agreement = same, ega_k = g$n_communities, row.names = NULL)
  })
  long <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(long)) stop("No split could be analysed.", call. = FALSE)
  n_ok <- length(unique(long$split))
  summ <- do.call(rbind, lapply(items, function(it) {
    x <- long[long$item == it, ]
    data.frame(item = it, flagged = mean(x$efa_flag), cross_loading = mean(x$efa_cross), low_loading = mean(x$efa_low),
               median_second = stats::median(x$second), median_primary = stats::median(x$primary), ega_agreement = mean(x$ega_agreement), stringsAsFactors = FALSE)
  }))
  list(summary = summ, long = long, n_splits = n_splits, n_ok = n_ok, ega_k = table(long[!duplicated(long$split), "ega_k"]))
}

# ── 9. One call for the whole workflow ───────────────────────────────────────

#' Run every stage in order. Used by the "Run full workflow" button and by tests.
#'
#' @param data data frame holding the items and any grouping / criterion columns
#' @param items item column names
#' @param group optional grouping column (invariance and group differences; two levels for the t-tests)
#' @param criteria optional named character vector, label = column, for validity correlations
#' @param prespecified optional named list (factor = items) of a structure fixed in advance, compared with the derived one
#' @param props named shares for EFA, EGA and CFA (rescaled to sum to 1). EGA must be above 0. A share of 0 skips that
#'   stage: with no EFA the final structure comes from the EGA alone; with no CFA the workflow stops at the final structure
#'   (no confirmatory model, validity, invariance or group differences, and a `prespecified` structure is not tested).
#' @param progress optional function(message) called between stages
psy_run_workflow <- function(data, items, group = NULL, criteria = NULL, strata = NULL, props = c(EFA = .30, EGA = .30, CFA = .40),
                             boot_iter = 500L, boot_type = "parametric", ncores = 1L, seed = 2026, factor_names = NULL,
                             prespecified = NULL, ega_sensitivity = TRUE, pa_iter = 200L, progress = NULL) {
  say <- function(m) if (is.function(progress)) progress(m)
  seed <- as.numeric(seed)
  data <- as.data.frame(data)
  props <- props[c("EFA", "EGA", "CFA")]
  if (anyNA(props) || any(props < 0) || sum(props) <= 0) stop("The EFA, EGA and CFA shares must be numbers of 0 or more.", call. = FALSE)
  if (props[["EGA"]] <= 0) stop("The EGA sample cannot be empty: EFA and CFA can be skipped (set to 0), EGA cannot.", call. = FALSE)
  props <- props / sum(props)
  use_efa <- props[["EFA"]] > 0; use_cfa <- props[["CFA"]] > 0
  ok <- stats::complete.cases(data[, items, drop = FALSE]); data <- data[ok, , drop = FALSE]
  sp <- psy_split_samples(nrow(data), props, strata = if (is.null(strata)) NULL else data[[strata]], seed = seed)
  s1 <- data[sp %in% "EFA", , drop = FALSE]; s2 <- data[sp %in% "EGA", , drop = FALSE]; s3 <- data[sp %in% "CFA", , drop = FALSE]
  for (k in c("EFA", "EGA", "CFA")) if (props[[k]] > 0 && sum(sp %in% k) == 0)
    stop(sprintf("The %s sample came out empty: there are too few respondents for this split.", k), call. = FALSE)
  if (nrow(s2) < length(items)) stop(sprintf("The EGA sample (n = %d) is smaller than the number of items (%d). Give EGA a larger share.", nrow(s2), length(items)), call. = FALSE)
  efa <- NULL
  if (use_efa) { say("EFA"); efa <- psy_efa(s1[items], n_iter = pa_iter, seed = seed) }
  say("EGA"); ega <- psy_ega(s2[items], boot_iter = boot_iter, boot_type = boot_type, ncores = ncores, seed = seed)
  say("EGA sensitivity")
  ega_alt <- if (isTRUE(ega_sensitivity)) tryCatch(psy_ega(s2[items], model = "TMFG", algorithm = "louvain", boot_iter = boot_iter, boot_type = boot_type,
                                                          ncores = ncores, seed = seed), error = function(e) NULL) else NULL
  st <- psy_final_structure(efa, ega, factor_names)
  if (length(st$factors) == 0) stop("Every item was flagged; nothing is left to confirm.", call. = FALSE)
  res <- if (use_cfa) psy_confirm(s3, st, group = group, criteria = criteria, prespecified = prespecified, progress = progress)
         else list(cfa = NULL, cfa_compare = NULL, scores = NULL, validity = NULL, invariance = NULL, group_diffs = NULL,
                   group = group, s3 = NULL, criteria_map = criteria)
  c(list(n = c(all = nrow(data), EFA = nrow(s1), EGA = nrow(s2), CFA = nrow(s3)), seed = seed, strata = strata, props = props, split = sp, items = items,
         efa = efa, ega = ega, ega_alt = ega_alt, structure = st, boot_type = boot_type, boot_iter = boot_iter), res)
}

#' Turn a typed-in expected structure into the named list (factor = items) that
#' `psy_run_workflow(prespecified = )` takes.
#'
#' @param items character, the questionnaire items chosen for the analysis.
#' @param factors character, the factor names the user typed (blanks and
#'   duplicates are dropped).
#' @param assignment named character vector (names = items) giving the factor
#'   each item belongs to; `""` or `NA` means "not part of the expected model".
#' @return list(structure, problems). `structure` is NULL when the input cannot
#'   form a usable model (needs two or more factors with two or more items each);
#'   `problems` holds plain-language reasons, empty when the structure is usable.
psy_expected_structure <- function(items, factors, assignment) {
  factors <- trimws(as.character(factors))
  factors <- unique(factors[nzchar(factors)])
  problems <- character()
  if (length(factors) < 2) {
    return(list(structure = NULL, problems = "Type at least two factor names, separated by commas."))
  }
  a <- as.character(assignment[items])
  a[is.na(a)] <- ""
  a[!a %in% factors] <- ""
  st <- lapply(factors, function(f) items[a == f])
  names(st) <- factors
  few <- names(st)[lengths(st) < 2]
  if (length(few)) {
    problems <- c(problems, sprintf("Give %s at least two items (a factor measured by one item cannot be tested).",
                                    paste(sprintf("\"%s\"", few), collapse = " and ")))
  }
  if (!length(problems) && length(unlist(st)) < 4) problems <- "Assign at least four items in total."
  list(structure = if (length(problems)) NULL else st, problems = problems)
}

#' The confirmatory stages (CFA, validity, invariance, group differences) for a
#' given final structure. Re-run alone when the user edits the structure.
psy_confirm <- function(s3, st, group = NULL, criteria = NULL, prespecified = NULL, progress = NULL) {
  say <- function(m) if (is.function(progress)) progress(m)
  say("CFA")
  cfa <- psy_cfa(s3, st$factors)
  cmp <- NULL
  models <- list(`Final structure` = st$factors)
  if (!is.null(prespecified) && all(unlist(prespecified) %in% names(s3))) models[["Pre-specified structure"]] <- prespecified
  models[["One factor (kept items)"]] <- list(General = unlist(st$factors, use.names = FALSE))
  if (length(models) > 1) cmp <- psy_cfa_compare(s3, models)
  scores <- psy_scores(s3, st$factors)
  gd <- inv <- val <- NULL
  if (!is.null(group) && group %in% names(s3)) {
    if (length(stats::na.omit(unique(s3[[group]]))) == 2) gd <- tryCatch(psy_group_diffs(scores, s3[[group]]), error = function(e) NULL)
    say("Invariance")
    inv <- tryCatch(psy_invariance(s3, st$factors, group), error = function(e) list(error = conditionMessage(e)))
  }
  if (length(criteria)) {
    cr <- as.data.frame(lapply(criteria, function(cn) suppressWarnings(as.numeric(s3[[cn]]))), stringsAsFactors = FALSE)
    names(cr) <- names(criteria)
    val <- psy_validity_cor(scores, cr)
  }
  list(cfa = cfa, cfa_compare = cmp, scores = scores, validity = val, invariance = inv, group_diffs = gd, group = group, s3 = s3, criteria_map = criteria)
}
