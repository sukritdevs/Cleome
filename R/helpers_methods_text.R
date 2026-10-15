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
    stat <- sprintf(" The estimated network contained %d of %d possible edges (density = %.2f).", nz, pairs, nz / max(pairs, 1))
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

  # ── Moderation / relative importance / batch ────────────────────────────────
  if (!is.null(ap$moderation)) {
    m <- ap$moderation
    add("Moderated network", sprintf("A moderated network model (Haslbeck, Borsboom, & Waldorp, 2021) with %s as moderator was fitted to %d variables (N = %d complete cases) using the mgm package. Networks were conditioned on the moderator at −1 SD, the mean and +1 SD (or at each category).",
                                     m$moderator, length(m$net_vars), m$n), c("haslbeck_moderated", "haslbeck_mgm"))
  }
  if (!is.null(ap$relimp)) {
    add("Relative importance network", sprintf("A relative importance network (LMG metric; Grömping, 2006) was estimated for %d variables to show how the explained variance of each variable is distributed across the others (cf. Robinaugh et al., 2014).", length(ap$relimp$vars)),
        c("groemping_relaimpo", "robinaugh_2014_relimp"))
  }
  if (!is.null(ap$batch)) {
    b <- ap$batch
    add("Batch estimation", sprintf("Networks for %d variable subsets (%s) were estimated with the same method and settings so that the subsets could be compared.", length(b$presets), .mt_list(b$presets)), character(0))
  }

  # ── Software ────────────────────────────────────────────────────────────────
  pk <- c(qgraph = "qgraph", bootnet = "bootnet")
  if (!is.null(rv$bridge_result)) pk <- c(pk, networktools = "networktools")
  if (!is.null(rv$r2_values) || identical(p$method, "mgm") || !is.null(ap$moderation)) pk <- c(pk, mgm = "mgm")
  if (!is.null(ap$comparison)) pk <- c(pk, NetworkComparisonTest = "NetworkComparisonTest")
  if (!is.null(rv$dag_object)) pk <- c(pk, if (identical(rv$dag_method, "pc")) c(pcalg = "pcalg") else c(bnlearn = "bnlearn"))
  vers <- vapply(pk, .mt_pkg_version, "")
  vtxt <- .mt_list(sprintf("%s (v%s)", names(pk), vers[names(pk)]))
  add("Software and reproducibility",
      sprintf("All analyses were run in R (v%s; R Core Team) using %s, through Cleome, a point-and-click interface to these packages. Bootstrap and permutation procedures used a fixed random seed, and a replication script that reproduces every reported analysis is available.",
              paste(R.version$major, R.version$minor, sep = "."), vtxt),
      c("epskamp_qgraph", "epskamp_bootnet"))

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

