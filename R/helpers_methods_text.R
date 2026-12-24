#' @include helpers_export_tables.R
NULL

# Structured Methods draft.
#
# methods_sections(rv) returns a list of sections, one per analysis that has
# actually been run in the session; each is list(heading, text, keys) where
# `keys` are the REFS entries cited in that text. The on-screen draft, the .txt
# download, the HTML report and the Word export all read from here so they never
# drift apart. Numbers (N, p, B, CS, edge counts, algorithm settings) come from
# the session, never from constants.

.mt_pkg_version <- function(pkg) tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NA_character_)
.mt_list <- function(x) {
  x <- x[nzchar(x)]
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
}
.mt_dlog <- function(rv, step, decision) {
  f <- get0(".apa_dlog_latest", mode = "function")
  if (is.null(f)) return(NULL)
  tryCatch(f(rv, step, decision), error = function(e) NULL)
}
.mt_int <- function(x) if (is.null(x) || is.na(x)) "?" else format(round(x), big.mark = ",")

methods_sections <- function(rv) {
  p   <- rv$estimation_params %||% list()
  ap  <- rv$analysis_params %||% list()
  net <- !is.null(rv$weight_matrix) && !is.null(rv$network_object)
  secs <- list()
  add <- function(heading, text, keys = character(0)) {
    if (is.null(text) || !nzchar(text)) return(invisible())
    secs[[length(secs) + 1]] <<- list(heading = heading, text = text, keys = keys)
  }

  # ── Sample and variables ────────────────────────────────────────────────────
  n <- p$n %||% (if (!is.null(rv$data)) nrow(rv$data) else NA)
  pv <- p$p %||% (if (net) ncol(rv$weight_matrix) else NA)
  if (!is.na(n) || !is.na(pv)) {
    types <- if (!is.null(rv$var_manifest) && net) {
      tt <- vapply(colnames(rv$weight_matrix), function(v) rv$var_manifest[[v]]$type %||% "continuous", "")
      tab <- table(tt)
      .mt_list(sprintf("%d %s", as.integer(tab), names(tab)))
    } else ""
    grp <- if (!is.null(rv$group_defs) && length(rv$group_defs) > 0) {
      sprintf(" Variables were organised into %d a priori group%s (%s).", length(rv$group_defs),
              if (length(rv$group_defs) == 1) "" else "s", .mt_list(vapply(rv$group_defs, `[[`, "", "name")))
    } else ""
    ratio <- if (!is.na(n) && !is.na(pv) && pv > 0) sprintf(" This gave %.1f observations per variable.", n / pv) else ""
    add("Sample and variables",
        sprintf("The network included %s variables%s, measured in %s participants.%s%s",
                .mt_int(pv), if (nzchar(types)) sprintf(" (%s)", types) else "", .mt_int(n), ratio, grp),
        c("fried_cramer", "epskamp_bootnet"))
  }

  # ── Missing data ────────────────────────────────────────────────────────────
  miss <- methods_extra_sentences(rv)$missing_data
  if (!is.null(miss) && !is.null(rv$data)) add("Missing data", trimws(miss), c("little_rubin", "van_buuren_mice", "doove_cart"))

  # ── Estimation ──────────────────────────────────────────────────────────────
  if (net) {
    est <- methods_estimation_sentence(rv)
    cor_txt <- if (identical(p$method, "ebicglasso")) {
      switch(as.character(p$cor_type %||% "cor_auto"),
        cor_auto = " Correlations were computed with the cor_auto procedure (polychoric, polyserial or Pearson correlations, depending on variable type; Epskamp et al., 2012).",
        spearman = " Spearman rank correlations were used as input.",
        cor      = " Pearson correlations were used as input.", "")
    } else ""
    lam <- if (identical(p$method, "ebicglasso") && !is.null(p$nlambda) && !is.na(p$nlambda))
      sprintf(" The regularisation path comprised %s penalty values.", p$nlambda) else ""
    wm <- rv$weight_matrix; k <- ncol(wm); pairs <- k * (k - 1) / 2
    nz <- sum(wm[upper.tri(wm)] != 0, na.rm = TRUE)
    stat <- sprintf(" The estimated network contained %d of %d possible edges (density = %s).", nz, pairs, apaw_num0(nz / max(pairs, 1), 2))
    keys <- switch(as.character(p$method), ebicglasso = c("friedman_glasso", "foygel_ebic", "epskamp_tutorial", "epskamp_qgraph"),
                   pcor = c("williams_rast"), ising = c("van_borkulo_ising"), mgm = c("haslbeck_mgm"),
                   bggm = c("williams_bggm"), character(0))
    add("Network estimation", paste0(est, cor_txt, lam, stat), c(keys, "isvoranu_epskamp"))
  }

  # ── Visualisation ───────────────────────────────────────────────────────────
  if (net) {
    v <- net_spec(rv$viz_display_settings, "network")
    lay <- switch(v$layout_algo,
      circle = "a circular layout", circle_grouped = "a circular layout grouped by node colour group",
      grid = "a grid layout", manual = "a manually arranged layout",
      kk = "the Kamada\u2013Kawai algorithm", mds = "multidimensional scaling of inverse edge weights",
      random = "a random seeded layout",
      "the Fruchterman\u2013Reingold force-directed algorithm (Fruchterman & Reingold, 1991)")
    thr <- if (v$edge_threshold > 0) sprintf(" Edges with an absolute weight below %.2f were hidden for display only.", v$edge_threshold) else ""
    add("Network visualisation",
        sprintf("Networks were visualised with the qgraph package (Epskamp et al., 2012) using %s. Edge width and saturation are proportional to absolute edge weight, positive and negative edges are drawn in different colours.%s", lay, thr),
        c("epskamp_qgraph", "fruchterman_reingold"))
  }

  # ── Centrality ──────────────────────────────────────────────────────────────
  if (net && !is.null(rv$centrality_df)) {
    cs <- rv$centrality_display_settings %||% list()
    nm <- c(Strength = "strength", ExpectedInfluence = "expected influence (1-step)", ExpectedInfluence2step = "expected influence (2-step)",
            Betweenness = "betweenness", Closeness = "closeness")
    meas <- cs$raw_measures %||% c("Strength", "ExpectedInfluence")
    meas <- c(meas, cs$raw_advanced_measures)
    scl <- function(m) switch(m %||% "raw", raw = "raw scores", z = "z-standardised scores", both = "both raw and z-standardised scores", "raw scores")
    entry <- .mt_dlog(rv, "Centrality", "Centrality measure scaling")
    add("Centrality",
        sprintf("Node centrality was quantified with %s (Opsahl et al., 2010; Robinaugh, Millner, & McNally, 2016). Strength, betweenness and closeness were shown as %s and expected influence as %s, following the recommendation to report raw scores rather than z-scores alone (Burger et al., 2023). Results were interpreted only for measures with adequate stability (see below).",
                .mt_list(unname(nm[intersect(meas, names(nm))])), scl(cs$mode), scl(cs$mode_ei)),
        c("opsahl_centrality", "robinaugh_ei", "burger_reporting_standards", "bringmann_centrality"))
  }

  # ── Communities and bridge ──────────────────────────────────────────────────
  if (net && !is.null(rv$community_membership)) {
    k <- length(unique(rv$community_membership)); src <- rv$community_source %||% "manual"
    cp <- ap$communities %||% list()
    alg <- switch(as.character(src),
      manual = "Communities were defined a priori from theory and the questionnaire structure.",
      walktrap = sprintf("Communities were detected with the walktrap algorithm (%s random-walk steps; Pons & Latapy, 2005).", cp$walktrap_steps %||% 4),
      louvain = "Communities were detected with the Louvain algorithm (Blondel et al., 2008), taking the modal solution over repeated runs.",
      leiden = sprintf("Communities were detected with the Leiden algorithm (resolution = %s; Traag et al., 2019).", cp$leiden_res %||% 1),
      infomap = "Communities were detected with the Infomap algorithm (Rosvall & Bergstrom, 2008).",
      spinglass = "Communities were detected with the spinglass algorithm.",
      ega = "Communities (dimensions) were identified with Exploratory Graph Analysis (Golino & Epskamp, 2017).",
      sprintf("Communities were determined using %s.", src))
    add("Community structure", sprintf("%s This yielded %d communit%s: %s.", alg, k, if (k == 1) "y" else "ies", .mt_list(rv$community_labels)),
        c("pons_walktrap", "blondel_louvain", "traag_leiden", "rosvall_infomap", "golino_ega"))
  }
  if (net && !is.null(rv$bridge_result)) {
    bs <- rv$bridge_display_settings %||% list()
    add("Bridge centrality",
        sprintf("Bridge centrality (bridge strength, bridge expected influence for 1 and 2 steps, and, where reported, bridge betweenness and closeness) was computed with the networktools package (Jones, Ma, & McNally, 2021) to identify nodes connecting the communities. Scores were shown as %s.",
                switch(bs$mode_ei %||% "both", raw = "raw scores", z = "z-standardised scores", "both raw and z-standardised scores")),
        c("jones_bridge", "jones_networktools", "burger_reporting_standards"))
  }

  # ── Predictability ──────────────────────────────────────────────────────────
  if (net && !is.null(rv$r2_values)) {
    r2 <- rv$r2_values
    add("Predictability",
        sprintf("Node predictability, the proportion of each node's variance explained by all of its neighbours, was computed with the mgm package (Haslbeck & Waldorp, 2020). Mean predictability was %.2f (range %.2f–%.2f) (Haslbeck & Fried, 2017).",
                mean(r2, na.rm = TRUE), min(r2, na.rm = TRUE), max(r2, na.rm = TRUE)),
        c("haslbeck_predictability", "haslbeck_pred_method", "haslbeck_mgm"))
  }

  # ── Accuracy and stability ──────────────────────────────────────────────────
  b_acc  <- tryCatch(length(rv$boot_accuracy$boots), error = function(e) 0L)
  b_stab <- tryCatch(length(rv$boot_stability$boots), error = function(e) 0L)
  if (b_acc > 0 || b_stab > 0) {
    parts <- character()
    if (b_acc > 0) {
      st <- tryCatch(stability_accuracy_stats(rv$boot_accuracy), error = function(e) NULL)
      parts <- c(parts, sprintf("Edge-weight accuracy was assessed with non-parametric case bootstrapping (B = %s), summarised by the mean and range of the width of the 95%% bootstrapped confidence intervals%s (Epskamp, Borsboom, & Fried, 2018; Burger et al., 2023).",
                                .mt_int(b_acc), if (!is.null(st)) sprintf(" (mean = %.3f, range %.3f–%.3f)", st$mean_width, st$min_width, st$max_width) else ""))
    }
    if (b_stab > 0) {
      cs <- rv$cs_coefficients
      cs_txt <- if (!is.null(cs) && length(cs) > 0)
        sprintf(" The CS-coefficients were %s.", .mt_list(sprintf("%.2f for %s", unlist(cs), tolower(.pretty_measure(names(cs)))))) else ""
      parts <- c(parts, sprintf("Centrality stability was assessed with case-dropping subset bootstrapping (B = %s); the correlation-stability (CS) coefficient is the largest proportion of cases that can be dropped while the correlation between the original and subset centrality orderings stays at or above .70, with values of at least .25 required and .50 preferred.%s",
                                .mt_int(b_stab), cs_txt))
    }
    add("Accuracy and stability", paste(parts, collapse = " "), c("epskamp_bootnet", "burger_reporting_standards"))
  }

  # ── Comparison ──────────────────────────────────────────────────────────────
  cmp <- ap$comparison
  nct <- .mt_dlog(rv, "Network Comparison", "Comparison method")
  if (!is.null(cmp) || !is.null(nct)) {
    what <- switch(as.character(cmp$type %||% ""), within = sprintf("two groups defined by %s", cmp$group_var %||% "a grouping variable"),
                   random = "two random halves of the sample (a replicability check)", multigroup = sprintf("all groups of %s", cmp$group_var %||% "a grouping variable"),
                   cross = "two datasets", subnet = "two variable subsets", "networks")
    txt <- sprintf("Networks for %s were compared.", what)
    if (isTRUE(cmp$do_nct) || !is.null(nct))
      txt <- paste(txt, sprintf("The Network Comparison Test (van Borkulo et al., 2023) was used to test invariance of network structure and global strength with %s permutations, and of individual edges with Holm correction.", format(cmp$nct_iter %||% 1000, big.mark = ",")))
    add("Network comparison", txt, c("van_borkulo_nct", "burger_reporting_standards"))
  }

  # ── DAG ─────────────────────────────────────────────────────────────────────
  if (!is.null(rv$dag_object)) {
    d <- ap$dag %||% list()
    dl <- .mt_dlog(rv, "DAG Estimation", "Algorithm")
    desc <- if (identical(rv$dag_method, "pc")) sprintf("the PC algorithm (alpha = %s)", d$pc_alpha %||% 0.05)
            else if (isTRUE(rv$dag_hc_bootstrap)) sprintf("score-based hill-climbing with the %s score (%s restarts, %s perturbations), averaged over %s bootstrap resamples with %s (Scutari, 2010; Briganti, Scutari, & McNally, 2023)",
                   d$score %||% "BIC", d$restart %||% 50, d$perturb %||% 100, .mt_int(rv$dag_n_boot),
                   if (identical(d$threshold_mode, "manual")) sprintf("a fixed retention threshold of %.2f", d$threshold %||% 0.85) else "the data-driven retention threshold of Scutari & Nagarajan (2013)")
            else sprintf("score-based hill-climbing with the %s score (Scutari, 2010)", d$score %||% "BIC")
    add("Directed acyclic graph",
        sprintf("An exploratory directed acyclic graph was estimated with %s. Arrow directions are hypotheses about possible ordering and not evidence of causation (Ryan, Bringmann, & Schuurman, 2022).", desc),
        c("scutari_bnlearn", "briganti_bayesian_networks_tutorial", "scutari_nagarajan_threshold", "kalisch_buhlmann_pc", "ryan_causal_network"))
  }

  # ── Moderation / relative importance / batch ────────────────────────────────
  if (!is.null(ap$moderation)) {
    m <- ap$moderation
    add("Moderated network", sprintf("A moderated network model (Haslbeck, Borsboom, & Waldorp, 2021) with %s as moderator was fitted to %d variables (N = %d complete cases) using the mgm package. Networks were conditioned on the moderator at −1 SD, the mean and +1 SD (or at each category).",
                                     m$moderator, length(m$net_vars), m$n), c("haslbeck_moderated", "haslbeck_mgm"))
  }
  if (!is.null(ap$relimp)) {
    add("Relative importance network", sprintf("A relative importance network (LMG metric; Grömping, 2006) was estimated for %d variables to show how the explained variance of each variable is distributed across the others (cf. Robinaugh et al., 2014): each variable was regressed on its neighbours in an EBICglasso network, and its R\u00b2 was divided among them.", length(ap$relimp$vars)),
        c("groemping_relaimpo", "robinaugh_2014_relimp"))
  }
  if (!is.null(ap$batch)) {
    b <- ap$batch
    add("Batch estimation", sprintf("Networks for %d variable subsets (%s) were estimated with the same method and settings so that the subsets could be compared.", length(b$presets), .mt_list(b$presets)), character(0))
  }

  if (!is.null(ap$temporal)) {
    t <- ap$temporal
    if (identical(t$method, "mlvar")) {
      rnd <- function(x) switch(x %||% "orthogonal", orthogonal = "random and uncorrelated", correlated = "random and correlated", fixed = "fixed")
      add("Networks over time", sprintf(
        "Temporal, contemporaneous and between-persons networks of %s were estimated with a multilevel vector autoregressive model (lag 1; mlVAR package; Epskamp et al., 2018), with %s as the person identifier%s. Temporal effects were modelled as %s across persons and contemporaneous effects as %s. Edges with p < %s are reported.",
        .mt_list(t$vars), t$id, if (nzchar(t$day %||% "")) sprintf(" and no lagged effects across days (%s)", t$day) else "",
        rnd(t$temporal_type), rnd(t$contemporaneous_type), sub("^0", "", format(t$alpha %||% .05))) |>
        paste(sprintf("Variables were standardised before estimation%s. A contemporaneous or between-persons edge was retained when %s of its two node-wise tests was significant%s.",
                      if (isTRUE(t$detrend)) ", after each person's linear trend was removed" else "",
                      if (identical(t$rule, "and")) "each" else "either",
                      if (isTRUE(t$fdr)) "; temporal edges were retained when significant after Benjamini-Hochberg control of the false discovery rate (cf. Bringmann et al., 2013)" else "")),
        c("epskamp_ggm_2018", if (isTRUE(t$fdr)) "bringmann_2013"))
    } else {
      add("Networks over time", sprintf(
        "Temporal, contemporaneous and between-persons networks of %s over %d waves were estimated with a panel graphical vector autoregressive model (Epskamp, 2020) in psychonetrics, with full-information maximum likelihood. The random intercepts separate stable differences between persons from within-person change (cf. Hamaker et al., 2015). Edges not significant at \u03b1 = %s were removed and the model was refitted%s.",
        .mt_list(names(t$series)), length(t$series[[1]]), sub("^0", "", format(t$prune_alpha %||% .01)),
        if (isTRUE(t$stepup)) "; edges were then added back one at a time while the BIC improved (step-up search)" else "") |>
        paste(if (isTRUE(t$detrend)) "Each wave was centred on its mean beforehand, removing change in the averages across waves." else ""),
        c("epskamp_panelgvar", "hamaker_clpm"))
    }
  }
  if (!is.null(ap$confirm)) {
    cf <- ap$confirm
    add("Confirmatory network testing", if (identical(cf$source, "split")) sprintf(
      "To test whether the network structure replicates, the sample was split at random into two halves (n = %s and n = %s). %s was estimated in the first half, and its structure (%d of %d possible edges) was fitted to the second half as a Gaussian graphical model with absent edges fixed to zero (psychonetrics; Kan et al., 2020). Fit was judged with the \u03c7\u00b2 test, CFI, TLI, RMSEA and SRMR (good: RMSEA \u2264 .05 and CFI > .97; acceptable: RMSEA \u2264 .08 and CFI \u2265 .95).",
      .mt_int(cf$n_explore), .mt_int(cf$n),
      if (identical(cf$explore, "pruned")) "A partial-correlation network, pruned recursively at \u03b1 = .01 and then extended by a step-up search on the BIC," else "An EBICglasso network",
      as.integer(cf$edges), as.integer(cf$possible))
      else sprintf("The structure of the estimated network (%d of %d possible edges) was fitted to an independent dataset (N = %s) as a Gaussian graphical model with absent edges fixed to zero (psychonetrics; Kan et al., 2020). Fit was judged with the \u03c7\u00b2 test, CFI, TLI, RMSEA and SRMR (good: RMSEA \u2264 .05 and CFI > .97; acceptable: RMSEA \u2264 .08 and CFI \u2265 .95).",
                   as.integer(cf$edges), as.integer(cf$possible), .mt_int(cf$n)),
      c("kan_2020"))
  }

  # ── EGA pipeline (psychometrics page) ───────────────────────────────────
  if (!is.null(rv$psy_result)) {
    add("EGA pipeline", paste(psy_methods_text(rv$psy_result), collapse = " "),
        c("anyan_2026", "golino_ega", "christensen_bootega", "wu_estabrook", "chen_2007"))
  }

  # ── Software ────────────────────────────────────────────────────────────────
  pk <- c(qgraph = "qgraph", bootnet = "bootnet")
  if (!is.null(rv$psy_result)) pk <- c(pk, psych = "psych", EGAnet = "EGAnet", lavaan = "lavaan", semTools = "semTools")
  if (!is.null(rv$bridge_result)) pk <- c(pk, networktools = "networktools")
  if (!is.null(rv$r2_values) || identical(p$method, "mgm") || !is.null(ap$moderation)) pk <- c(pk, mgm = "mgm")
  if (!is.null(ap$comparison)) pk <- c(pk, NetworkComparisonTest = "NetworkComparisonTest")
  if (identical(ap$temporal$method, "mlvar")) pk <- c(pk, mlVAR = "mlVAR")
  if (identical(ap$temporal$method, "panelgvar") || !is.null(ap$confirm)) pk <- c(pk, psychonetrics = "psychonetrics")
  if (!is.null(rv$dag_object)) pk <- c(pk, if (identical(rv$dag_method, "pc")) c(pcalg = "pcalg") else c(bnlearn = "bnlearn"))
  vers <- vapply(pk, .mt_pkg_version, "")
  vtxt <- .mt_list(sprintf("%s (v%s)", names(pk), vers[names(pk)]))
  add("Software and reproducibility",
      sprintf("All analyses were run in R (v%s; R Core Team, %s) using %s, through Cleome (v%s; Bhatnagar, 2026), a point-and-click interface to these packages. Bootstrap and permutation procedures used a fixed random seed, and a replication script that reproduces every reported analysis is available.",
              paste(R.version$major, R.version$minor, sep = "."), R.version$year, vtxt, .apa_reference_records()[["cleome_software"]]$version %||% ""),
      c("epskamp_qgraph", "epskamp_bootnet", "cleome_software"))

  secs
}

#' All REFS keys cited by a set of sections.
methods_reference_keys <- function(secs) unique(unlist(lapply(secs, `[[`, "keys")))

#' Plain-text reference lines for a set of REFS keys.
methods_reference_lines <- function(keys) {
  keys <- intersect(keys, names(REFS))
  lab <- vapply(keys, function(k) REFS[[k]][1], "")
  keys <- keys[order(tolower(lab))]
  vapply(keys, function(k) {
    r <- REFS[[k]]
    paste0(sub(" — ", ". ", r[1]), if (!is.na(r[2])) paste0(" ", r[2]) else "")
  }, "")
}

#' Full plain-text Methods draft (run-in headings, references at the end).
methods_paragraph_text <- function(rv) {
  secs <- methods_sections(rv)
  if (length(secs) == 0) return("Run an analysis first: the Methods draft is built from what you have done.")
  body <- vapply(secs, function(s) sprintf("%s. %s", s$heading, s$text), "")
  refs <- methods_reference_lines(methods_reference_keys(secs))
  paste0(paste(body, collapse = "\n\n"), "\n\nREFERENCES\n", paste(refs, collapse = "\n"))
}
