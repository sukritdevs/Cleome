#' @include helpers_ui_state.R
NULL

# Networks over time, and testing a network on new data.
#
# Diary / experience-sampling data (one row per measurement, many per person): mlVAR
# (Epskamp et al., 2018) gives three networks, each a partial-correlation or regression network:
#   temporal         - fixed lag-1 regressions of each variable on every variable at the previous
#                      measurement, within persons (directed; rows = from, columns = to);
#   contemporaneous  - partial correlations of the residuals at the same measurement, within persons;
#   between          - partial correlations of the person means.
# Panel data (one row per person, a column per wave, 3 or more waves): psychonetrics' panel GVAR
# (Epskamp, 2020) gives the same three networks with a random intercept per variable, so stable
# differences between people do not show up as lagged effects (cf. Hamaker et al., 2015).
#
# Confirmatory network testing (Kan et al., 2020): the edges a network has (its zero pattern) are
# fixed, and that structure is fitted to other data as a Gaussian graphical model with
# psychonetrics. Its fit says whether the structure holds there, with the usual SEM fit indices.

# ── Shape of the data ─────────────────────────────────────────────────────────

# Columns that could identify persons in long data: some column must increase within most persons
# (so a Likert item is never taken for an id), and each person needs several rows.
tn_guess_long <- function(df) {
  n <- nrow(df)
  cand <- names(df)[vapply(df, function(x) {
    k <- length(unique(x[!is.na(x)]))
    k >= 3 && k <= n / 3
  }, logical(1))]
  for (id in cand) {
    ord <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], id)
    for (tcol in ord) {
      inc <- tapply(df[[tcol]], df[[id]], function(v) { v <- v[!is.na(v)]; length(v) > 2 && all(diff(v) > 0) })
      if (mean(inc, na.rm = TRUE) > .9) return(list(id = id, beep = tcol))
    }
  }
  NULL
}

# Panel columns: stem + separator + wave marker (sleep_t1, sleep_t2, ...; or sleep_1, sleep_2).
# A separator is required, so an item called INT1 is not read as wave 1 of "IN".
tn_wave_series <- function(cols) {
  m <- regmatches(cols, regexec("^(.+?)[._-](?:[tTwW](?:ave)?)?([0-9]+)$", cols))
  ok <- lengths(m) == 3
  if (!any(ok)) return(list())
  stem <- vapply(m[ok], `[`, "", 2); wave <- as.integer(vapply(m[ok], `[`, "", 3))
  out <- lapply(split(seq_along(stem), stem), function(i) cols[ok][i][order(wave[i])])
  Filter(function(s) length(s) >= 3, out)
}

# ── Diary data: mlVAR ─────────────────────────────────────────────────────────

TN_RANDOM <- c(orthogonal = "Random, uncorrelated", correlated = "Random, correlated", fixed = "Fixed (the same for everyone)")

# rule: contemporaneous and between-persons edges have two p-values (one from each node's model);
#   "or" keeps an edge if either is significant (mlVAR's default), "and" requires both (Epskamp et al., 2018).
# detrend: removes each person's linear trend over time first (mlVAR full_detrend); a trend violates
#   stationarity (Bringmann et al., 2013). fdr: Benjamini-Hochberg control of the temporal edges, as
#   Bringmann et al. (2013) did, instead of an uncorrected alpha.
fit_mlvar_networks <- function(df, vars, id, beep = NULL, day = NULL, temporal = "orthogonal",
                               contemporaneous = "orthogonal", alpha = .05, rule = "or", detrend = FALSE, fdr = FALSE) {
  if (!requireNamespace("mlVAR", quietly = TRUE)) stop("The mlVAR package is not installed.")
  if (length(vars) < 2) stop("Choose at least two variables.")
  if (!is.null(beep) && !nzchar(beep)) beep <- NULL   # "" from an empty choice in the page
  if (!is.null(day) && !nzchar(day)) day <- NULL
  d <- df[, unique(c(vars, id, beep, day)), drop = FALSE]
  args <- list(data = d, vars = vars, idvar = id, lags = 1, temporal = temporal, contemporaneous = contemporaneous,
               estimator = "lmer", verbose = FALSE, full_detrend = isTRUE(detrend))
  if (!is.null(beep) && nzchar(beep)) args$beepvar <- beep
  if (!is.null(day) && nzchar(day)) args$dayvar <- day
  fit <- suppressWarnings(suppressMessages(do.call(mlVAR::mlVAR, args)))
  get <- function(type, nonsig) {
    m <- suppressWarnings(mlVAR::getNet(fit, type, nonsig = nonsig, alpha = alpha, rule = rule))
    dimnames(m) <- list(vars, vars); m
  }
  n_per <- table(d[[id]][stats::complete.cases(d[, vars])])
  trends <- tn_trend_check(d, vars, id, beep)
  temporal_net <- get("temporal", "hide")
  if (isTRUE(fdr)) {
    # mlVAR stores Beta as [outcome, predictor, lag]; the drawn network is predictor (row) -> outcome (column).
    P <- t(fit$results$Beta$P[, , 1])
    keep <- matrix(stats::p.adjust(P, "BH") < alpha, nrow(P))
    temporal_net <- get("temporal", "show") * keep
  }
  list(method = "mlvar", vars = vars, id = id, beep = beep, day = day, alpha = alpha,
       temporal_type = temporal, contemporaneous_type = contemporaneous,
       temporal = temporal_net, contemporaneous = get("contemporaneous", "hide"),
       # The between-person network needs person means that differ; mlVAR refuses it otherwise.
       between = tryCatch(get("between", "hide"), error = function(e) NULL),
       temporal_all = get("temporal", "show"),
       rule = rule, detrend = isTRUE(detrend), fdr = isTRUE(fdr),
       trends = trends, n_persons = length(n_per), n_obs = sum(n_per), t_median = stats::median(n_per), t_min = min(n_per))
}

# A rough check of stationarity: for each variable, the share of persons whose scores show a linear
# trend over the measurement order (p < .05). Bringmann et al. (2013) compared models with and without
# person-specific trends; applied studies test each series (e.g. KPSS). About 5% are expected by chance.
tn_trend_check <- function(d, vars, id, beep = NULL) {
  t_of <- if (!is.null(beep) && nzchar(beep %||% "")) d[[beep]] else stats::ave(seq_len(nrow(d)), d[[id]], FUN = seq_along)
  vapply(vars, function(v) {
    p <- tapply(seq_len(nrow(d)), d[[id]], function(i) {
      y <- d[[v]][i]; x <- t_of[i]; ok <- stats::complete.cases(y, x)
      if (sum(ok) < 10 || stats::sd(y[ok]) == 0) return(NA_real_)
      summary(stats::lm(y[ok] ~ x[ok]))$coefficients[2, 4]
    })
    mean(p < .05, na.rm = TRUE)
  }, numeric(1))
}

# ── Panel data: panel GVAR ────────────────────────────────────────────────────

# detrend: centre each wave on its mean, so that change in the average over waves (which the model's
# stationarity assumption excludes) is removed first, as applied studies do by regressing each variable
# on time.
fit_panel_networks <- function(df, series, prune_alpha = .01, stepup = TRUE, detrend = FALSE) {
  if (!requireNamespace("psychonetrics", quietly = TRUE)) stop("The psychonetrics package is not installed.")
  waves <- unique(lengths(series))
  if (length(waves) != 1 || waves < 3) stop("Every variable needs the same number of waves, at least three.")
  design <- do.call(rbind, series); rownames(design) <- names(series)
  if (isTRUE(detrend)) for (col in unlist(series)) df[[col]] <- df[[col]] - mean(df[[col]], na.rm = TRUE)
  mod <- psychonetrics::panelgvar(df[unlist(series)], vars = design, estimator = "FIML", verbose = FALSE)
  mod <- psychonetrics::runmodel(mod, verbose = FALSE)
  saturated <- mod
  # Epskamp (2020): prune at alpha = .01, then add edges back while BIC improves (pruning alone
  # finds too few true edges in his simulations). The step-up search is the fast variant.
  if (!is.null(prune_alpha)) {
    mod <- psychonetrics::runmodel(psychonetrics::prune(mod, alpha = prune_alpha, verbose = FALSE), verbose = FALSE)
    if (isTRUE(stepup)) mod <- tryCatch(psychonetrics::stepup(mod, criterion = "bic", verbose = FALSE), error = function(e) mod)
  }
  named <- function(m) { dimnames(m) <- list(names(series), names(series)); m }
  utils::capture.output(fm <- psychonetrics::fit(mod))   # fit() also prints its table
  utils::capture.output(fs <- psychonetrics::fit(saturated))
  cmp <- tryCatch(utils::capture.output(cm <- psychonetrics::compare(saturated = saturated, final = mod)), error = function(e) NULL)
  # PDC rows are "from", columns "to", as in the mlVAR temporal network above.
  list(method = "panelgvar", vars = names(series), series = series, waves = waves, prune_alpha = prune_alpha,
       temporal = named(psychonetrics::getmatrix(mod, "PDC")),
       contemporaneous = named(psychonetrics::getmatrix(mod, "omega_zeta_within")),
       between = named(psychonetrics::getmatrix(mod, "omega_zeta_between")),
       fit = stats::setNames(fm$Value, fm$Measure), fit_saturated = stats::setNames(fs$Value, fs$Measure),
       stepup = isTRUE(stepup) && !is.null(prune_alpha), detrend = isTRUE(detrend), n_persons = nrow(df))
}

# Strongest edges of a network as text rows (directed: from -> to).
tn_top_edges <- function(m, directed = FALSE, k = 5) {
  idx <- which(m != 0, arr.ind = TRUE)
  if (!directed) idx <- idx[idx[, 1] < idx[, 2], , drop = FALSE]
  else idx <- idx[idx[, 1] != idx[, 2], , drop = FALSE]
  if (!nrow(idx)) return(data.frame(From = character(0), To = character(0), Weight = numeric(0)))
  out <- data.frame(From = rownames(m)[idx[, 1]], To = colnames(m)[idx[, 2]], Weight = m[idx], stringsAsFactors = FALSE)
  utils::head(out[order(-abs(out$Weight)), ], k)
}

tn_edge_count <- function(m, directed = FALSE) {
  if (directed) sum(m[row(m) != col(m)] != 0) else sum(m[upper.tri(m)] != 0)
}

# ── Confirmatory network testing ──────────────────────────────────────────────

# A random split of n rows into an exploratory and a confirmatory half.
tn_split_half <- function(n, seed = 2026) {
  set.seed(seed)
  explore <- sort(sample.int(n, floor(n / 2)))
  list(explore = explore, confirm = setdiff(seq_len(n), explore))
}

# Fit the structure of `adjacency` (non-zero = edge) to `data` as a Gaussian graphical model.
# Returns the fit indices of the confirmatory model.
confirm_network <- function(adjacency, data, estimator = "ML") {
  if (!requireNamespace("psychonetrics", quietly = TRUE)) stop("The psychonetrics package is not installed.")
  vars <- colnames(adjacency)
  if (!all(vars %in% names(data))) stop("These variables are missing from the confirmatory data: ",
                                        paste(setdiff(vars, names(data)), collapse = ", "))
  adj <- (adjacency != 0) * 1; diag(adj) <- 0
  d <- data[, vars, drop = FALSE]
  # Missing values: full-information ML (in psychonetrics an estimator, not a missing-data option).
  if (anyNA(d) && identical(estimator, "ML")) estimator <- "FIML"
  mod <- psychonetrics::ggm(d, omega = adj, estimator = estimator, verbose = FALSE)
  mod <- psychonetrics::runmodel(mod, verbose = FALSE)
  utils::capture.output(fm <- psychonetrics::fit(mod))
  f <- stats::setNames(fm$Value, fm$Measure)
  list(chisq = f[["chisq"]], df = f[["df"]], p = f[["pvalue"]], cfi = f[["cfi"]], tli = f[["tli"]],
       rmsea = f[["rmsea"]], rmsea_lo = f[["rmsea.ci.lower"]], rmsea_hi = f[["rmsea.ci.upper"]], srmr = f[["srmr"]],
       n = nrow(d), edges = sum(adj[upper.tri(adj)]), possible = choose(length(vars), 2), estimator = estimator,
       npar = f[["npar"]],
       omega = psychonetrics::getmatrix(mod, "omega"))
}

# The criteria Kan et al. (2020) used for confirmatory network fit (after Schermelleh-Engel et al., 2003):
# good when RMSEA <= .05 and CFI > .97; acceptable when RMSEA <= .08 and CFI >= .95; RMSEA above .10
# unacceptable. Rough guides, as for factor models.
tn_confirm_verdict <- function(r) {
  good <- isTRUE(r$rmsea <= .05 && r$cfi > .97)
  acceptable <- isTRUE(r$rmsea <= .08 && r$cfi >= .95)
  if (good) "good" else if (acceptable) "acceptable" else "poor"
}

# The structure to test, from the exploratory half: EBICglasso (Cleome's default network) or, as in
# Kan et al. (2020), the full partial-correlation network pruned at alpha = .01 (psychonetrics). Their
# code (github.com/kjkan/mcfarland) prunes recursively and then runs a step-up search on BIC; pruning
# once without the step-up keeps far fewer edges (39 instead of 53 on their WAIS-IV data) and fits the
# second sample much worse.
tn_explore_structure <- function(df, method = c("ebicglasso", "pruned"), gamma = .5, cor_method = "cor_auto", alpha = .01) {
  method <- match.arg(method)
  if (method == "ebicglasso") {
    net <- bootnet::estimateNetwork(df, default = "EBICglasso", tuning = gamma, corMethod = cor_method, verbose = FALSE)
    adj <- net$graph
  } else {
    if (!requireNamespace("psychonetrics", quietly = TRUE)) stop("The psychonetrics package is not installed.")
    m <- psychonetrics::runmodel(psychonetrics::ggm(df, estimator = "ML", verbose = FALSE), verbose = FALSE)
    m <- psychonetrics::runmodel(psychonetrics::prune(m, alpha = alpha, recursive = TRUE, verbose = FALSE), verbose = FALSE)
    m <- tryCatch(psychonetrics::stepup(m, alpha = alpha, criterion = "bic", verbose = FALSE), error = function(e) m)
    adj <- psychonetrics::getmatrix(m, "omega")
  }
  dimnames(adj) <- list(names(df), names(df))
  adj
}

.tn_num0 <- function(x, d = 3) sub("^(-?)0\\.", "\\1.", formatC(round(x, d) + 0, format = "f", digits = d))
.tn_p <- function(p) if (is.na(p)) "p not available" else if (p < .001) "p < .001" else paste("p =", .tn_num0(p, 3))

# The fit as reported: chi2(df) = x, p, CFI, TLI, RMSEA [90% CI], SRMR.
tn_fit_text <- function(r) {
  sprintf("\u03c7\u00b2(%d) = %.2f, %s, CFI = %s, TLI = %s, RMSEA = %s, 90%% CI [%s, %s], SRMR = %s",
          as.integer(r$df), r$chisq, .tn_p(r$p), .tn_num0(r$cfi), .tn_num0(r$tli), .tn_num0(r$rmsea),
          .tn_num0(r$rmsea_lo), .tn_num0(r$rmsea_hi), .tn_num0(r$srmr))
}
