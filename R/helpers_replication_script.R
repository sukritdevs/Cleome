#' @include helpers_apa_export.R
NULL

# Replication script builder.
#
# Builds a runnable R script that reproduces exactly what has been done in the
# current session: only the analyses that have actually been run are included,
# with the parameter values that were in force (estimation settings, bootstrap
# sizes, community algorithm and its settings, plot settings, comparison and
# DAG settings, ...). Everything comes from `rv`:
#   rv$estimation_params, rv$var_manifest, rv$viz_display_settings,
#   rv$centrality_display_settings, rv$bridge_display_settings,
#   rv$community_* , rv$boot_accuracy / rv$boot_stability, rv$analysis_params
#   (recorded by each module when it runs, see record_analysis()), the DAG
#   fields, and the decision log.

#' Record the parameters an analysis was run with, for the replication script.
record_analysis <- function(rv, key, params) {
  cur <- shiny::isolate(rv$analysis_params) %||% list()
  cur[[key]] <- params
  rv$analysis_params <- cur
  invisible(NULL)
}

.rs_q   <- function(x) paste0('"', gsub('(["\\\\])', "\\\\\\1", as.character(x)), '"')
.rs_vec <- function(x) paste0("c(", paste(.rs_q(x), collapse = ", "), ")")
.rs_num <- function(x, default = "NA") if (is.null(x) || length(x) == 0 || is.na(x[1])) default else format(x[1], trim = TRUE, digits = 10)
.rs_lgl <- function(x) if (isTRUE(x)) "TRUE" else "FALSE"
.rs_section <- function(n, title) sprintf("# ---- %s. %s %s\n", n, title, strrep("-", max(3, 62 - nchar(title))))

#' The script as a single string.
build_replication_script <- function(rv) {
  p       <- rv$estimation_params %||% list()
  method  <- p$method %||% NA_character_
  ap      <- rv$analysis_params %||% list()
  has_net <- !is.null(rv$network_object) && !is.null(rv$weight_matrix)
  seed    <- suppressWarnings(as.integer(rv$dag_seed_used %||% ap$seed %||% 42L)); if (is.na(seed)) seed <- 42L
  out <- character(); add <- function(...) out <<- c(out, paste0(...))
  sec <- 0L; nxt <- function() { sec <<- sec + 1L; sec }

  raw_vars <- if (has_net) colnames(rv$weight_matrix) else character(0)
  if (length(raw_vars) == 0 && !is.null(rv$var_manifest))
    raw_vars <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
  map <- node_label_map(rv)
  labels <- if (!is.null(map)) relabel_nodes(raw_vars, map) else raw_vars

  # which packages are actually needed
  pk <- c("qgraph", "bootnet", "igraph")
  if (identical(method, "ising")) pk <- c(pk, "IsingFit")
  if (identical(method, "mgm") || !is.null(rv$r2_values) || !is.null(ap$moderation)) pk <- c(pk, "mgm")
  if (identical(method, "bggm")) pk <- c(pk, "BGGM")
  if (!is.null(rv$bridge_result)) pk <- c(pk, "networktools")
  if (identical(rv$community_source, "ega") || !is.null(rv$ega_result)) pk <- c(pk, "EGAnet")
  if (!is.null(ap$comparison)) pk <- c(pk, "NetworkComparisonTest")
  if (!is.null(rv$dag_object)) pk <- c(pk, if (identical(rv$dag_method, "pc")) "pcalg" else "bnlearn")
  if (!is.null(ap$relimp)) pk <- c(pk, "relaimpo")
  if ((rv$missing_method %||% "") %in% c("mice_pmm", "mice_cart")) pk <- c(pk, "mice")
  if (identical(rv$missing_method, "missforest")) pk <- c(pk, "missForest")
  if (!is.null(ap$powercalc)) pk <- c(pk, "powerly")
  if (identical(ap$temporal$method, "mlvar")) pk <- c(pk, "mlVAR")
  if (identical(ap$temporal$method, "panelgvar") || !is.null(ap$confirm)) pk <- c(pk, "psychonetrics")
  pk <- unique(pk)

  add("# Cleome: R replication script\n",
      "# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n",
      "# Cite Cleome as: Bhatnagar, S. (2026). Cleome: A network analysis tool (Version 1.0.1) [Computer software]. https://doi.org/10.5281/zenodo.25456346\n",
      "# Dataset: ", rv$data_name %||% "(unnamed)", "  |  Method: ", method %||% "no network estimated yet",
      "  |  N = ", p$n %||% "?", ", p = ", p$p %||% "?", "\n",
      "# Only the analyses run in the app session are included, with the settings that were used.\n",
      "# Every value below (including plot settings) is taken from the session; edit as needed.\n\n")

  add(.rs_section(nxt(), "Packages and reproducibility"))
  add("required_packages <- ", .rs_vec(pk), "\n",
      "for (pkg in required_packages) if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)\n",
      "invisible(lapply(required_packages, library, character.only = TRUE))\n",
      "set.seed(", seed, ")   # seed used for every resampling / random procedure below\n\n")

  add(.rs_section(nxt(), "Data and variables"))
  add("# data <- rio::import(", .rs_q(paste0(rv$data_name %||% "your_data", ".csv")), ")   # <- point this at your file\n")
  if (length(raw_vars) > 0) {
    add("vars   <- ", .rs_vec(raw_vars), "\n",
        "labels <- ", .rs_vec(labels), "   # display labels chosen in the app\n",
        "df <- data[, vars]\n")
    types <- vapply(raw_vars, function(v) rv$var_manifest[[v]]$type %||% "continuous", "")
    add("# variable types in the app: ", paste(sprintf("%s = %s", raw_vars, types), collapse = ", "), "\n\n")
  } else add("# vars <- c(\"var1\", \"var2\")   # no variables selected yet\n# df <- data[, vars]\n\n")

  mm <- rv$missing_method %||% "pairwise"
  add(.rs_section(nxt(), "Missing data"))
  add(switch(mm,
    mean = paste0("for (v in names(df)) if (is.numeric(df[[v]])) df[[v]][is.na(df[[v]])] <- mean(df[[v]], na.rm = TRUE)   # mean substitution\n\n"),
    mice_pmm = paste0("imp <- mice::mice(df, m = ", rv$mice_m %||% 5, ", method = \"pmm\", seed = ", seed, ", printFlag = FALSE)   # multiple imputation (PMM)\n",
                      "df  <- mice::complete(imp, 1)   # the app estimates on the first completed dataset", if (identical(rv$mi_pool_mode, "pooled")) " (pooled mode: repeat for 1..m and average the edge weights)" else "", "\n\n"),
    mice_cart = paste0("imp <- mice::mice(df, m = ", rv$mice_m %||% 5, ", method = \"cart\", seed = ", seed, ", printFlag = FALSE)   # multiple imputation (CART)\n",
                       "df  <- mice::complete(imp, 1)\n\n"),
    missforest = "imp <- missForest::missForest(df); df <- imp$ximp   # random-forest imputation\n\n",
    listwise = "df <- df[complete.cases(df), ]   # listwise deletion\n\n",
    "# pairwise deletion: handled inside estimateNetwork() via missing = \"pairwise\"\n\n"))
  miss_arg <- if (identical(mm, "listwise")) "listwise" else "pairwise"

  add("colnames(df) <- labels   # use the display labels from here on\n\n")

  # ── estimation ─────────────────────────────────────────────────────────────
  add(.rs_section(nxt(), "Network estimation"))
  if (!has_net) {
    add("# No network has been estimated in the app yet.\n\n")
  } else {
    add(switch(as.character(method),
      ebicglasso = paste0("network <- bootnet::estimateNetwork(df, default = \"EBICglasso\",\n",
                          "  corMethod = ", .rs_q(p$cor_type %||% "cor_auto"), ", tuning = ", .rs_num(p$gamma, "0.5"),
                          ", nlambda = ", .rs_num(p$nlambda, "100"), ", missing = ", .rs_q(miss_arg), ")\n"),
      pcor = paste0("network <- bootnet::estimateNetwork(df, default = \"pcor\", threshold = ", .rs_num(p$alpha_pcor, "0.05"), ", missing = ", .rs_q(miss_arg), ")\n"),
      cor  = "network <- bootnet::estimateNetwork(df, default = \"cor\", corMethod = \"cor\")\n",
      ising = paste0("fit <- IsingFit::IsingFit(as.matrix(df), AND = ", .rs_lgl(identical(p$ising_rule %||% "AND", "AND")), ", plot = FALSE)\n",
                     "network <- list(graph = fit$weiadj)   # Ising networks are not bootnet objects\n"),
      mgm = {
        tl <- tryCatch(mgm_type_level(stats::setNames(as.data.frame(matrix(0, 1, length(raw_vars))), raw_vars), rv$var_manifest), error = function(e) NULL)
        paste0(if (!is.null(tl)) paste0("mgm_type  <- ", .rs_vec(tl$type), "\n",
                                        "mgm_level <- c(", paste(ifelse(tl$type == "g", "1", "NA"), collapse = ", "), ")   # replace NA with the number of categories\n") else "",
               "network <- bootnet::estimateNetwork(df, default = \"mgm\", type = mgm_type, level = mgm_level,\n",
               "  criterion = ", .rs_q(p$mgm_criterion %||% "EBIC"), ", tuning = ", .rs_num(p$mgm_tuning, "0.25"),
               ", order = ", .rs_num(p$mgm_k, "2"), ", rule = ", .rs_q(p$mgm_rule %||% "AND"), ", missing = \"listwise\")\n")
      },
      bggm = paste0("fit <- BGGM::explore(df, iter = ", .rs_num(p$bggm_iter, "5000"), ")\n",
                    "network <- list(graph = BGGM::select(fit)$pcor_adj)   # partial correlations of selected edges\n"),
      "network <- bootnet::estimateNetwork(df, default = \"EBICglasso\", tuning = 0.5)\n"))
    add("W <- network$graph   # weight matrix\n\n")

    # ── visualisation ────────────────────────────────────────────────────────
    v <- net_spec(rv$viz_display_settings, "network")
    cm <- rv$community_membership
    grp_code <- if (!is.null(cm) && identical(v$node_color_by, "community") && length(cm) == ncol(rv$weight_matrix))
      paste0("groups <- factor(", .rs_vec(rv$community_labels[cm]), ", levels = ", .rs_vec(rv$community_labels), ")\n") else "groups <- NULL\n"
    pos <- rv$viz_layout$positions
    lay_code <- if (is.matrix(pos) && nrow(pos) == ncol(rv$weight_matrix)) {
      paste0("# node positions exactly as drawn in the app (cached layout: ", v$layout_algo, ")\n",
             "layout <- matrix(c(", paste(signif(pos, 5), collapse = ", "), "), ncol = 2)\n")
    } else {
      paste0("layout <- ", .rs_q(if (v$layout_algo %in% c("circle", "spring")) v$layout_algo else "spring"), "\n")
    }
    add(.rs_section(nxt(), "Network figure (settings from the Visualise page)"))
    add(grp_code, lay_code,
        "qgraph::qgraph(W, layout = layout, labels = labels, groups = groups,\n",
        "  vsize = ", .rs_num(max(2, v$node_size * 0.28)), ", label.cex = ", .rs_num(max(0.4, v$label_size / 15)),
        ", esize = ", .rs_num(max(1, v$edge_max_width * 0.6)), ",\n",
        "  minimum = ", .rs_num(v$edge_threshold), ", curve = ", .rs_num(v$edge_curve), ", curveAll = ", .rs_lgl(abs(v$edge_curve) > 0),
        ", edge.labels = ", .rs_lgl(v$show_edge_labels), ",\n",
        "  posCol = ", .rs_q(v$pos_color), ", negCol = ", .rs_q(v$neg_color),
        ", bg = ", .rs_q(if (isTRUE(v$bg_transparent)) "transparent" else v$bg_color),
        ", border.color = ", .rs_q(v$node_border), ")\n\n")
  }

  # ── centrality ─────────────────────────────────────────────────────────────
  if (has_net && !is.null(rv$centrality_df)) {
    cs_ <- rv$centrality_display_settings %||% list()
    meas <- cs_$raw_measures %||% c("Strength", "ExpectedInfluence")
    mode <- cs_$mode %||% "raw"; mode_ei <- cs_$mode_ei %||% "both"
    add(.rs_section(nxt(), "Centrality"))
    add("centrality_raw <- qgraph::centrality_auto(W)$node.centrality   # raw scores (Strength, Betweenness, Closeness, ExpectedInfluence)\n",
        "centrality_raw$ExpectedInfluence2step <- as.numeric(W %*% centrality_raw$ExpectedInfluence)   # 2-step EI\n",
        "centrality_z <- as.data.frame(scale(centrality_raw))   # z-scores\n",
        "# scaling used in the app: strength/betweenness/closeness = ", mode, ", expected influence = ", mode_ei, "\n",
        "# measures shown: ", paste(meas, collapse = ", "), "\n",
        "# Report raw scores alongside z-scores (Burger et al., 2023).\n",
        "qgraph::centralityPlot(network, include = ", .rs_vec(intersect(c("Strength", "ExpectedInfluence", "Betweenness", "Closeness"), meas)),
        ", scale = ", .rs_q(if (identical(mode, "z")) "z-scores" else "raw"), ", orderBy = \"", if (identical(cs_$sort_by %||% "none", "none")) "default" else "Strength", "\")\n\n")
  }

  # ── communities & bridge ───────────────────────────────────────────────────
  if (has_net && !is.null(rv$community_membership)) {
    cp <- ap$communities %||% list()
    add(.rs_section(nxt(), "Communities"))
    src <- rv$community_source %||% "manual"
    if (identical(src, "manual") || is.null(cp$algo)) {
      add("membership <- ", .rs_vec(rv$community_labels[rv$community_membership]), "   # defined a priori in the app\n")
    } else {
      add("g <- igraph::graph_from_adjacency_matrix(abs(W), mode = \"undirected\", weighted = TRUE, diag = FALSE)\n",
          switch(cp$algo,
            walktrap = paste0("membership <- igraph::membership(igraph::cluster_walktrap(g, steps = ", .rs_num(cp$walktrap_steps, "4"), "))\n"),
            louvain  = paste0("membership <- igraph::membership(igraph::cluster_louvain(g))   # the app takes the modal solution over ", .rs_num(cp$louvain_runs, "100"), " runs\n"),
            leiden   = paste0("membership <- leiden::leiden(g, resolution_parameter = ", .rs_num(cp$leiden_res, "1"), ")\n"),
            infomap  = paste0("membership <- igraph::membership(igraph::cluster_infomap(g, nb.trials = ", .rs_num(cp$infomap_trials, "10"), "))\n"),
            spinglass = paste0("membership <- igraph::membership(igraph::cluster_spinglass(g, spins = ", .rs_num(cp$spinglass_spins, "25"), "))\n"),
            ega = paste0("ega <- EGAnet::EGA(df, model = \"glasso\", plot.EGA = FALSE)\nmembership <- ega$wc\n"),
            paste0("membership <- igraph::membership(igraph::cluster_walktrap(g))\n")),
          "# app result: ", paste(rv$community_labels[rv$community_membership], collapse = ", "), "\n")
    }
    add("\n")
    if (!is.null(rv$bridge_result)) {
      add(.rs_section(nxt(), "Bridge centrality"))
      add("bridge_res <- networktools::bridge(W, communities = as.character(membership))\n",
          "bridge_res   # Bridge Strength, Bridge EI (1- and 2-step), Bridge Betweenness, Bridge Closeness\n",
          "plot(bridge_res, order = \"raw\", include = c(\"Bridge Strength\", \"Bridge Expected Influence (1-step)\"))\n\n")
    }
  }

  # ── predictability ─────────────────────────────────────────────────────────
  if (has_net && !is.null(rv$r2_values)) {
    add(.rs_section(nxt(), "Predictability (R-squared)"))
    tl <- tryCatch(mgm_type_level(stats::setNames(as.data.frame(matrix(0, 1, length(raw_vars))), raw_vars), rv$var_manifest), error = function(e) NULL)
    add("mgm_fit  <- mgm::mgm(as.matrix(df), type = ", if (!is.null(tl)) .rs_vec(tl$type) else "rep(\"g\", ncol(df))",
        ", level = ", if (!is.null(tl)) paste0("c(", paste(ifelse(tl$type == "g", "1", "NA"), collapse = ", "), ")") else "rep(1, ncol(df))",
        ", k = 2, verbatim = TRUE)\n",
        "pred <- predict(mgm_fit, as.matrix(df))\n",
        "pred$errors   # R2 per node (accuracy for binary / categorical nodes)\n\n")
  }

  # ── bootstraps ─────────────────────────────────────────────────────────────
  b_acc  <- tryCatch(length(rv$boot_accuracy$boots), error = function(e) 0L)
  b_stab <- tryCatch(length(rv$boot_stability$boots), error = function(e) 0L)
  if (has_net && (b_acc > 0 || b_stab > 0)) {
    add(.rs_section(nxt(), "Accuracy and stability (bootstrap)"))
    if (b_acc > 0)
      add("boot_acc <- bootnet::bootnet(network, nBoots = ", b_acc, ", type = \"nonparametric\", statistics = c(\"edge\", \"strength\", \"expectedInfluence\"), nCores = 1)\n",
          "summary(boot_acc, statistics = \"edge\")   # mean and range of the 95% CI widths\n",
          "plot(boot_acc, labels = TRUE, order = \"sample\")\n",
          "plot(boot_acc, \"edge\", plot = \"difference\", onlyNonZero = TRUE, order = \"sample\")\n")
    if (b_stab > 0) {
      stab_measures <- intersect(c("strength", "expectedInfluence", "betweenness", "closeness"), names(rv$cs_coefficients %||% list()))
      if (length(stab_measures) == 0) stab_measures <- c("strength", "expectedInfluence")
      add("boot_stab <- bootnet::bootnet(network, nBoots = ", b_stab, ", type = \"case\", statistics = ", .rs_vec(stab_measures), ", nCores = 1)\n",
          "plot(boot_stab, statistics = ", .rs_vec(stab_measures), ")\n",
          "bootnet::corStability(boot_stab)   # CS-coefficients (>= 0.25 minimum, >= 0.50 good)\n")
    }
    add("\n")
  }

  # ── DAG ────────────────────────────────────────────────────────────────────
  if (!is.null(rv$dag_object)) {
    add(.rs_section(nxt(), "Directed acyclic graph (DAG)"))
    dl <- .apa_dlog_latest(rv, "DAG Estimation", "Algorithm")
    dv <- rv$dag_display_settings %||% list()
    add("df_dag <- df[complete.cases(df), ]\n")
    if (identical(rv$dag_method, "pc")) {
      add("cor_mat <- qgraph::cor_auto(df_dag)\n",
          "dag_fit <- pcalg::pc(suffStat = list(C = cor_mat, n = nrow(df_dag)), indepTest = pcalg::gaussCItest, alpha = ",
          .rs_num(ap$dag$pc_alpha, "0.05"), ", labels = colnames(df_dag))\n")
    } else if (isTRUE(rv$dag_hc_bootstrap)) {
      add("dag_boot <- bnlearn::boot.strength(df_dag, R = ", .rs_num(rv$dag_n_boot, "500"), ", algorithm = \"hc\",\n",
          "  algorithm.args = list(score = ", .rs_q(ap$dag$score %||% "bic-g"), ", restart = ", .rs_num(ap$dag$restart, "50"), ", perturb = ", .rs_num(ap$dag$perturb, "100"), "))\n",
          "dag_fit  <- bnlearn::averaged.network(dag_boot", if (identical(ap$dag$threshold_mode, "manual")) paste0(", threshold = ", .rs_num(ap$dag$threshold, "0.85")) else "", ")\n")
    } else {
      add("dag_fit <- bnlearn::hc(df_dag, score = ", .rs_q(ap$dag$score %||% "bic-g"), ", restart = ", .rs_num(ap$dag$restart, "50"), ", perturb = ", .rs_num(ap$dag$perturb, "100"), ")\n")
    }
    add("# app result: ", if (!is.null(dl)) dl$choice else "", "\n\n")
  }

  # ── comparison ─────────────────────────────────────────────────────────────
  cmp <- ap$comparison
  if (!is.null(cmp)) {
    add(.rs_section(nxt(), "Network comparison"))
    add("# comparison type in the app: ", cmp$type %||% "?", if (!is.null(cmp$group_var)) paste0(" (grouping variable: ", cmp$group_var, ")") else "", "\n")
    if (identical(cmp$type, "within") && !is.null(cmp$group_var)) {
      add("g <- data[[", .rs_q(cmp$group_var), "]]; lv <- sort(unique(na.omit(g)))[1:2]\n",
          "d1 <- df[!is.na(g) & g == lv[1], ]; d2 <- df[!is.na(g) & g == lv[2], ]\n")
    } else if (identical(cmp$type, "random")) {
      add("idx <- sample(nrow(df)); half <- floor(nrow(df) / 2)   # random split-half (seed set above)\n",
          "d1 <- df[idx[1:half], ]; d2 <- df[idx[(half + 1):nrow(df)], ]\n")
    } else add("# d1 <- ...; d2 <- ...   # the two data sets compared\n")
    if (isTRUE(cmp$do_nct))
      add("nct <- NetworkComparisonTest::NCT(d1, d2, gamma = ", .rs_num(cmp$gamma, "0.5"), ", it = ", .rs_num(cmp$nct_iter, "1000"),
          ", binary.data = FALSE, test.edges = TRUE, edges = \"all\", p.adjust.methods = \"holm\")\n",
          "nct$glstrinv.pval; nct$nwinv.pval   # global strength and structure invariance\n")
    add("\n")
  }

  # ── moderated / relative importance ────────────────────────────────────────
  if (!is.null(ap$moderation)) {
    m <- ap$moderation
    add(.rs_section(nxt(), "Moderated network"))
    add("mod_vars <- ", .rs_vec(c(m$net_vars, m$moderator)), "\n",
        "d_mod <- data[, mod_vars]; d_mod <- d_mod[complete.cases(d_mod), ]\n",
        "mod_fit <- mgm::mgm(as.matrix(d_mod), type = rep(\"g\", ncol(d_mod)), level = rep(1, ncol(d_mod)),\n",
        "  moderators = ", length(m$net_vars) + 1, ", lambdaSel = \"CV\")   # moderator = ", m$moderator, "\n",
        "cond <- mgm::condition(mod_fit, values = list(`", length(m$net_vars) + 1, "` = c(-1, 0, 1)[2]))   # repeat for -1 / 0 / +1 (SD units)\n\n")
  }
  if (!is.null(ap$relimp)) {
    add(.rs_section(nxt(), "Relative importance network"))
    add("relimp <- bootnet::estimateNetwork(data[, ", .rs_vec(ap$relimp$vars), "], default = \"relimp\", normalized = FALSE, type = \"lmg\",\n",
        "  structureDefault = \"EBICglasso\", missing = \"listwise\")\n",
        "qgraph::qgraph(relimp$graph, directed = TRUE, layout = ", .rs_q(ap$relimp$layout %||% "circle"), ")\n\n")
  }
  if (!is.null(ap$batch)) {
    b <- ap$batch
    add(.rs_section(nxt(), "Batch networks (one network per variable preset)"))
    add("# presets run: ", paste(b$presets, collapse = ", "), "   |  method: ", b$method, "   |  extras: ", paste(b$extras %||% "none", collapse = ", "), "\n")
    for (nm in names(b$preset_vars %||% list()))
      add("preset_", make.names(nm), " <- ", .rs_vec(b$preset_vars[[nm]]), "\n")
    add("# For each preset: df_p <- data[, preset_<name>]; then repeat the estimation call from section 'Network estimation'.\n\n")
  }

  if (!is.null(ap$temporal)) {
    t <- ap$temporal
    add(.rs_section(nxt(), "Networks over time"))
    if (identical(t$method, "mlvar")) {
      add("tn_fit <- mlVAR::mlVAR(data, vars = ", .rs_vec(t$vars), ", idvar = ", .rs_q(t$id),
          if (nzchar(t$beep %||% "")) paste0(", beepvar = ", .rs_q(t$beep)) else "",
          if (nzchar(t$day %||% "")) paste0(", dayvar = ", .rs_q(t$day)) else "",
          ",\n  lags = 1, temporal = ", .rs_q(t$temporal_type), ", contemporaneous = ", .rs_q(t$contemporaneous_type),
          ", estimator = \"lmer\", full_detrend = ", .rs_lgl(t$detrend), ")\n",
          "rule <- ", .rs_q(t$rule %||% "or"), "\n",
          if (isTRUE(t$fdr)) paste0("P <- t(tn_fit$results$Beta$P[, , 1])   # temporal p-values, rows = from\n",
                                   "temporal <- mlVAR::getNet(tn_fit, \"temporal\", nonsig = \"show\") * (matrix(p.adjust(P, \"BH\"), nrow(P)) < ", .rs_num(t$alpha), ")\n")
          else paste0("temporal        <- mlVAR::getNet(tn_fit, \"temporal\", nonsig = \"hide\", alpha = ", .rs_num(t$alpha), ")   # rows = from, columns = to\n"),
          "contemporaneous <- mlVAR::getNet(tn_fit, \"contemporaneous\", nonsig = \"hide\", alpha = ", .rs_num(t$alpha), ", rule = rule)\n",
          "between         <- mlVAR::getNet(tn_fit, \"between\", nonsig = \"hide\", alpha = ", .rs_num(t$alpha), ", rule = rule)\n\n")
    } else {
      if (isTRUE(t$detrend)) add("for (col in unlist(", deparse(t$series), ")) data[[col]] <- data[[col]] - mean(data[[col]], na.rm = TRUE)   # centre each wave\n")
      add("design <- rbind(\n", paste0("  ", names(t$series), " = ", vapply(t$series, .rs_vec, ""), collapse = ",\n"), "\n)\n",
          "pg <- psychonetrics::panelgvar(data[, as.vector(t(design))], vars = design, estimator = \"FIML\")\n",
          "pg <- psychonetrics::runmodel(pg)\n",
          "pg <- psychonetrics::runmodel(psychonetrics::prune(pg, alpha = ", .rs_num(t$prune_alpha), "))\n",
          if (isTRUE(t$stepup)) "pg <- psychonetrics::stepup(pg, criterion = \"bic\")   # add edges back while BIC improves (Epskamp, 2020)\n",
          "psychonetrics::fit(pg)\n",
          "temporal        <- psychonetrics::getmatrix(pg, \"PDC\")   # rows = from, columns = to\n",
          "contemporaneous <- psychonetrics::getmatrix(pg, \"omega_zeta_within\")\n",
          "between         <- psychonetrics::getmatrix(pg, \"omega_zeta_between\")\n\n")
    }
  }
  if (!is.null(ap$confirm)) {
    cf <- ap$confirm
    add(.rs_section(nxt(), "Confirmatory network testing"))
    if (identical(cf$source, "split")) {
      add("cf_vars <- ", .rs_vec(cf$vars), "\n",
          "set.seed(2026)\n",
          "explore <- sort(sample.int(nrow(data), floor(nrow(data) / 2))); confirm <- setdiff(seq_len(nrow(data)), explore)\n",
          if (identical(cf$explore, "pruned")) paste0(
            "cf_net <- psychonetrics::runmodel(psychonetrics::ggm(data[explore, cf_vars], estimator = \"ML\"))\n",
            "cf_net <- psychonetrics::runmodel(psychonetrics::prune(cf_net, alpha = 0.01, recursive = TRUE))   # as in Kan et al. (2020)\n",
            "cf_net <- psychonetrics::stepup(cf_net, alpha = 0.01, criterion = \"bic\")\n",
            "structure <- (psychonetrics::getmatrix(cf_net, \"omega\") != 0) * 1\n")
          else paste0(
            "cf_net <- bootnet::estimateNetwork(data[explore, cf_vars], default = \"EBICglasso\", tuning = ", .rs_num(cf$gamma),
            ", corMethod = ", .rs_q(cf$cor_method %||% "cor_auto"), ")\n",
            "structure <- (cf_net$graph != 0) * 1\n"),
          "cf_data <- data[confirm, cf_vars]\n")
    } else {
      add("structure <- (W != 0) * 1   # W: the weight matrix from section 'Network estimation'\n",
          "cf_data <- read.csv(", .rs_q(cf$file %||% "confirmatory_data.csv"), ", check.names = FALSE)[, colnames(structure)]\n")
    }
    add("diag(structure) <- 0\n",
        "cf <- psychonetrics::ggm(cf_data, omega = structure, estimator = if (anyNA(cf_data)) \"FIML\" else \"ML\")\n",
        "cf <- psychonetrics::runmodel(cf)\n",
        "psychonetrics::fit(cf)   # chisq, df, pvalue, cfi, tli, rmsea (90% CI), srmr\n\n")
  }

  # ── scale validation ───────────────────────────────────────────────────────
  if (!is.null(rv$psy_result)) {
    add(.rs_section(nxt(), "EGA pipeline (EFA, EGA, CFA, invariance)"))
    body <- psy_replication_script(rv$psy_result)
    body <- sub("^[^\n]*\n[^\n]*\n", "", body)                       # drop the standalone header lines
    body <- gsub("library\\(psych\\); library\\(EGAnet\\); library\\(lavaan\\); library\\(semTools\\)\n", "", body)
    add("library(psych); library(EGAnet); library(lavaan); library(semTools)\n", "dat <- data   # the imported data frame\n", body, "\n\n")
  }

  add(.rs_section(nxt(), "Session information"))
  add("sessionInfo()\n")
  paste(out, collapse = "")
}
