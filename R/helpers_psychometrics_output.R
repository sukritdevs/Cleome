#' @include helpers_psychometrics.R
NULL

# Plots, tables and draft write-up for the Psychometrics page.
# Pure functions of the result list returned by psy_run_workflow().

# ── formatting ───────────────────────────────────────────────────────────────
.psy_f <- function(x, d = 2) {
  s <- formatC(x, format = "f", digits = d); s[is.na(x)] <- "NA"; sub("^(-?)0\\.", "\\1.", s)
}
.psy_p <- function(p) ifelse(is.na(p), "NA", ifelse(p < .001, "< .001", paste0("= ", .psy_f(p, 3))))
.psy_pc <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "< .001", .psy_f(p, 3)))

#' How to refer to a stage's sample in running text: "sample 2" when all stages ran, or "the EGA sample"
#' when the EFA stage was skipped (the numbers would otherwise start at 2).
psy_sample_label <- function(res, stage) {
  if (is.null(res$efa) && stage != "EFA") return(sprintf("the %s sample", stage))
  paste("sample", c(EFA = 1, EGA = 2, CFA = 3)[[stage]])
}
.psy_cap <- function(x) sub("^(.)", "\\U\\1", x, perl = TRUE)

# ── plots ────────────────────────────────────────────────────────────────────
psy_plot_scree <- function(efa, text_size = 11) {
  K <- length(efa$eigenvalues)
  lab <- c("Correlation-matrix eigenvalues (scree, Kaiser)", "Factor eigenvalues (observed)", "Factor eigenvalues (parallel analysis, simulated mean)")
  df <- data.frame(k = rep(seq_len(K), 3), v = c(efa$eigenvalues, efa$parallel$observed[seq_len(K)], efa$parallel$simulated[seq_len(K)]),
                   src = factor(rep(lab, each = K), lab))
  ggplot(df, aes(k, v, colour = src, shape = src, linetype = src)) +
    geom_hline(yintercept = 1, colour = "grey65", linetype = "dotted") + geom_line() + geom_point(size = 2) +
    scale_colour_manual(values = c("#1B1B1B", "#3B4C77", "#A6432A")) + scale_x_continuous(breaks = seq_len(K)) +
    labs(x = "Factor number", y = "Eigenvalue", colour = NULL, shape = NULL, linetype = NULL) +
    theme_bw(base_size = text_size) + theme(legend.position = "bottom", legend.direction = "vertical", panel.grid.minor = element_blank())
}

#' Item stability from the bootstrap: share of replicates in which each item stayed in its community.
psy_plot_stability <- function(ega, text_size = 11) {
  it <- ega$items
  if (is.null(it) || all(is.na(it$stability))) return(NULL)
  it$item <- factor(it$item, rev(it$item)); it$community <- factor(it$community)
  ggplot(it, aes(stability, item, colour = community)) +
    geom_vline(xintercept = PSY_RULES$stability_min, linetype = "dashed", colour = "grey55") +
    geom_segment(aes(x = 0, xend = stability, yend = item), colour = "grey82") + geom_point(size = 3) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, .25)) +
    scale_colour_manual(values = unname(OKABE_ITO_PSY[seq_along(levels(it$community))])) +
    labs(x = "Item stability (share of bootstrap replicates)", y = NULL, colour = "Community",
         caption = sprintf("Dashed line: %s, below which an item is treated as unstable.", .psy_f(PSY_RULES$stability_min))) +
    theme_bw(base_size = text_size) + theme(panel.grid.minor = element_blank(), legend.position = "bottom")
}

psy_plot_loadings <- function(cfa, text_size = 11) {
  ld <- cfa$loadings
  ld$item <- factor(ld$item, rev(ld$item))
  ggplot(ld, aes(loading, item, colour = factor)) +
    geom_segment(aes(x = 0, xend = loading, yend = item), linewidth = .6) + geom_point(size = 2.6) +
    geom_text(aes(label = .psy_f(loading)), nudge_x = .06, size = text_size / 3.2, show.legend = FALSE) +
    scale_x_continuous(limits = c(0, 1.1), breaks = seq(0, 1, .25)) +
    scale_colour_manual(values = unname(OKABE_ITO_PSY[seq_along(unique(ld$factor))])) +
    labs(x = "Standardised loading", y = NULL, colour = NULL) +
    theme_bw(base_size = text_size) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
}

OKABE_ITO_PSY <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000")

#' Cohen's d (second group minus first) for each score, with 95% CI.
psy_plot_effects <- function(gd, text_size = 11) {
  gd$score <- factor(gd$score, rev(gd$score))
  ggplot(gd, aes(d, score)) + geom_vline(xintercept = 0, colour = "grey50") +
    geom_errorbar(aes(xmin = d_lower, xmax = d_upper), orientation = "y", width = .2, colour = "#444444") +
    geom_point(size = 2.6, colour = "#3B4C77") +
    labs(x = sprintf("Cohen's d (%s minus %s), 95%% CI", gd$group2[1], gd$group1[1]), y = NULL) +
    theme_bw(base_size = text_size) + theme(panel.grid.minor = element_blank())
}

#' Heat-map table of validity correlations (labels show r; stars after Holm correction).
psy_plot_validity <- function(val, text_size = 11) {
  val$star <- ifelse(val$p_adjusted < .001, "***", ifelse(val$p_adjusted < .01, "**", ifelse(val$p_adjusted < .05, "*", "")))
  val$score <- factor(val$score, rev(unique(val$score))); val$criterion <- factor(val$criterion, unique(val$criterion))
  ggplot(val, aes(criterion, score, fill = r)) + geom_tile(colour = "white") +
    geom_text(aes(label = paste0(.psy_f(r), star)), size = text_size / 3.2) +
    scale_fill_gradient2(low = "#A6432A", mid = "white", high = "#3B4C77", midpoint = 0, limits = c(-1, 1), name = "r") +
    labs(x = NULL, y = NULL) + theme_minimal(base_size = text_size) + theme(panel.grid = element_blank())
}

# ── tables ───────────────────────────────────────────────────────────────────
#' Publication-style tables, named; each a data.frame with display strings.
psy_tables <- function(res) {
  out <- list()
  st <- res$structure$table
  if (is.null(res$efa)) {   # no EFA sample: the table has no EFA columns
    out$`Table 1. EGA by item` <- data.frame(
      Item = paste0(st$item, ifelse(st$removed, "*", "")), `EGA community` = st$ega_community,
      `Item stability` = ifelse(is.na(st$ega_stability), "", paste0(round(100 * st$ega_stability), "%")),
      `Network loading` = .psy_f(st$ega_network_loading), `Removed because` = st$reason, check.names = FALSE, stringsAsFactors = FALSE)
  } else {
    out$`Table 1. EFA and EGA by item` <- data.frame(
      Item = paste0(st$item, ifelse(st$removed, "*", "")), `EFA factor` = st$efa_factor, `EFA primary loading` = .psy_f(st$efa_primary),
      `EFA second loading` = .psy_f(st$efa_second), h2 = .psy_f(st$h2), `EGA community` = st$ega_community,
      `Item stability` = ifelse(is.na(st$ega_stability), "", paste0(round(100 * st$ega_stability), "%")),
      `Network loading` = .psy_f(st$ega_network_loading), `Removed because` = st$reason, check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!is.null(res$cfa)) {
    ix <- res$cfa$indices
    out$`Table 2a. CFA fit` <- data.frame(Model = "Final structure", `chi2` = .psy_f(ix["chisq"]), df = ix["df"], p = .psy_pc(ix["p"]),
      SRMR = .psy_f(ix["srmr"], 3), `RMSEA [90% CI]` = sprintf("%s [%s, %s]", .psy_f(ix["rmsea"], 3), .psy_f(ix["rmsea_lo"], 3), .psy_f(ix["rmsea_hi"], 3)),
      CFI = .psy_f(ix["cfi"], 3), TLI = .psy_f(ix["tli"], 3), check.names = FALSE, row.names = NULL)
    if (!is.null(res$cfa_compare)) out$`Table 2a. CFA fit` <- psy_compare_table(res$cfa_compare)
    ld <- res$cfa$loadings
    out$`Table 2b. Standardised loadings` <- data.frame(Factor = ld$factor, Item = ld$item, Loading = .psy_f(ld$loading), SE = .psy_f(ld$se), `R2` = .psy_f(ld$r2), check.names = FALSE)
    rl <- res$cfa$reliability
    out$`Table 2c. Reliability and discriminant validity` <- data.frame(Factor = rl$factor, Items = rl$items, Alpha = .psy_f(rl$alpha),
      `Composite reliability` = .psy_f(rl$composite_reliability), AVE = .psy_f(rl$AVE), MSV = .psy_f(rl$MSV),
      `AVE > MSV` = ifelse(rl$discriminant_ok, "yes", "no"), check.names = FALSE)
    if (!is.null(res$cfa$factor_cor)) {
      fc <- res$cfa$factor_cor; fc[upper.tri(fc, diag = TRUE)] <- NA
      out$`Table 2d. Factor correlations` <- cbind(Factor = rownames(fc), as.data.frame(apply(fc, 2, function(v) ifelse(is.na(v), "", .psy_f(v))), stringsAsFactors = FALSE), row.names = NULL)
    }
  }
  inv <- res$invariance
  if (!is.null(inv) && is.null(inv$error)) {
    t <- inv$table
    out$`Table 3. Measurement invariance` <- data.frame(Step = t$step, `chi2` = .psy_f(t$chisq.scaled), df = t$df.scaled,
      `RMSEA [90% CI]` = sprintf("%s [%s, %s]", .psy_f(t$rmsea.scaled, 3), .psy_f(t$rmsea.ci.lower.scaled, 3), .psy_f(t$rmsea.ci.upper.scaled, 3)),
      CFI = .psy_f(t$cfi.scaled, 3), TLI = .psy_f(t$tli.scaled, 3), `Compared with` = ifelse(is.na(t$compared_with), "", t$compared_with),
      ddf = ifelse(is.na(t$ddf), "", t$ddf), dCFI = ifelse(is.na(t$dCFI), "", .psy_f(t$dCFI, 3)), dRMSEA = ifelse(is.na(t$dRMSEA), "", .psy_f(t$dRMSEA, 3)),
      Decision = ifelse(is.na(t$decision), "", t$decision), check.names = FALSE)
  }
  if (!is.null(res$robustness)) out$`Table S1. Stability of item decisions across random splits` <- psy_robustness_table(res$robustness)
  if (!is.null(res$validity))
    out$`Table 4. Correlations with criterion measures` <- data.frame(Score = res$validity$score, Criterion = res$validity$criterion, n = res$validity$n,
      r = .psy_f(res$validity$r), `95% CI` = sprintf("[%s, %s]", .psy_f(res$validity$lower), .psy_f(res$validity$upper)),
      p = .psy_pc(res$validity$p), `p (adjusted)` = .psy_pc(res$validity$p_adjusted), check.names = FALSE)
  if (!is.null(res$incremental))
    out$`Table 5. Incremental validity` <- data.frame(Outcome = res$incremental$outcome, `Step 1` = res$incremental$base, `Added` = res$incremental$added,
      `R2 step 1` = .psy_f(res$incremental$R2_base, 3), `R2 step 2` = .psy_f(res$incremental$R2_full, 3), `Delta R2` = .psy_f(res$incremental$delta_R2, 3),
      beta = .psy_f(res$incremental$beta), F = .psy_f(res$incremental$F), p = .psy_pc(res$incremental$p), check.names = FALSE)
  if (!is.null(res$group_diffs)) {
    g <- res$group_diffs
    out$`Table 6. Group differences` <- data.frame(Score = g$score, `Mean (SD), first group` = sprintf("%s (%s)", .psy_f(g$mean1), .psy_f(g$sd1)),
      `Mean (SD), second group` = sprintf("%s (%s)", .psy_f(g$mean2), .psy_f(g$sd2)), Difference = .psy_f(g$diff), `t (df)` = sprintf("%s (%s)", .psy_f(g$t), round(g$df)),
      `p (adjusted)` = .psy_pc(g$p_adjusted), d = .psy_f(g$d), `95% CI` = sprintf("[%s, %s]", .psy_f(g$d_lower), .psy_f(g$d_upper)), check.names = FALSE)
  }
  out
}

psy_robustness_table <- function(rb) {
  s <- rb$summary
  data.frame(Item = s$item, `Flagged by EFA` = paste0(round(100 * s$flagged), "%"), `For a cross-loading` = paste0(round(100 * s$cross_loading), "%"),
             `For a low loading` = paste0(round(100 * s$low_loading), "%"), `Median primary loading` = .psy_f(s$median_primary),
             `Median second loading` = .psy_f(s$median_second), `EGA agreement` = .psy_f(s$ega_agreement), check.names = FALSE)
}

psy_robustness_sentence <- function(rb) {
  hi <- rb$summary[rb$summary$flagged >= .5, ]
  sprintf("To check how much the item decisions depended on the random split, the split, EFA and EGA were repeated %d times. %s", rb$n_ok,
          if (nrow(hi)) sprintf("%s %s flagged in %s of the splits, so %s decision is not robust to the split.", paste(hi$item, collapse = ", "),
                                if (nrow(hi) == 1) "was" else "were", paste0(round(100 * hi$flagged), "%", collapse = ", "), if (nrow(hi) == 1) "that" else "those")
          else "No item was flagged in half or more of the splits.")
}

psy_compare_table <- function(cmp) {
  data.frame(Model = cmp$model, Items = cmp$items, Factors = cmp$factors, `chi2` = .psy_f(cmp$chisq), df = cmp$df, p = .psy_pc(cmp$p), SRMR = .psy_f(cmp$srmr, 3),
             `RMSEA [90% CI]` = sprintf("%s [%s, %s]", .psy_f(cmp$rmsea, 3), .psy_f(cmp$rmsea_lo, 3), .psy_f(cmp$rmsea_hi, 3)),
             CFI = .psy_f(cmp$cfi, 3), TLI = .psy_f(cmp$tli, 3), check.names = FALSE)
}

# ── draft write-up ───────────────────────────────────────────────────────────
#' Methods paragraphs written from what was actually run.
psy_methods_text <- function(res) {
  n <- res$n; it <- length(res$items)
  has_efa <- !is.null(res$efa); has_cfa <- !is.null(res$cfa)
  boot <- if (res$ega$boot_iter > 0) sprintf("%s %s bootstrap replicates (bootEGA)", format(res$ega$boot_iter, big.mark = ","), res$ega$boot_type) else "no bootstrap"
  # which samples were used, in the order of the stages that ran
  parts <- c(if (has_efa) sprintf("sample 1 for exploratory factor analysis (n = %d)", n[["EFA"]]),
             sprintf("%s for exploratory graph analysis (n = %d)", psy_sample_label(res, "EGA"), n[["EGA"]]),
             if (has_cfa) sprintf("%s for confirmatory modelling%s (n = %d)", psy_sample_label(res, "CFA"),
                                  if (!is.null(res$validity) || !is.null(res$invariance)) ", validity and invariance" else "", n[["CFA"]]))
  design <- if (length(parts) == 1) sprintf("The sample (N = %d with complete responses on the %d items) was used in full for exploratory graph analysis (n = %d); no separate exploratory factor analysis or confirmatory sample was set aside.",
                                            n[["all"]], it, n[["EGA"]])
            else sprintf("The sample (N = %d with complete responses on the %d items) was randomly divided%s into %s non-overlapping subsamples so that each stage used independent data: %s, following Anyan et al. (2026).",
                         n[["all"]], it, if (!is.null(res$strata)) paste0(" within levels of ", res$strata) else "",
                         c("two", "three")[length(parts) - 1], paste0(paste(parts[-length(parts)], collapse = ", "), " and ", parts[length(parts)]))
  c(
    design,
    if (has_efa) sprintf("Exploratory factor analysis. Sampling adequacy was checked with the Kaiser-Meyer-Olkin index and Bartlett's test. The number of factors was judged from the Kaiser criterion, the scree plot and parallel analysis. Factors were extracted by weighted least squares from the %s correlation matrix (psych) and rotated obliquely (promax). Items were flagged for a primary loading below %s or a second loading of %s or more.",
            res$efa$correlation, .psy_f(PSY_RULES$primary_min), .psy_f(PSY_RULES$cross_max)),
    sprintf("Exploratory graph analysis. A Gaussian graphical model was estimated with %s and communities were found with the %s algorithm (EGAnet). Robustness was assessed with %s: the median number of dimensions, the structural consistency of each dimension and the stability of each item (items below %s were treated as unstable). Network loadings were computed for each item%s. Items were removed from the final structure when %stheir EGA item stability was below %s or their network loading below %s.",
            if (res$ega$model == "glasso") "the graphical lasso with extended BIC (EBICglasso)" else "a triangulated maximally filtered graph (TMFG)",
            if (res$ega$algorithm == "walktrap") "Walktrap" else "Louvain", boot, .psy_f(PSY_RULES$stability_min),
            if (!is.null(res$ega_alt)) sprintf("; as a sensitivity analysis the model was re-estimated with %s and %s communities", if (res$ega_alt$model == "TMFG") "TMFG" else "EBICglasso", if (res$ega_alt$algorithm == "louvain") "Louvain" else "Walktrap") else "",
            if (has_efa) "flagged in the EFA, or when " else "",
            .psy_f(PSY_RULES$stability_min), .psy_f(PSY_RULES$netload_min)),
    if (has_cfa) sprintf("Confirmatory factor analysis was run in %s with lavaan using %s. Fit was judged by the scaled chi-square, SRMR, RMSEA, CFI and TLI. Coefficient alpha, composite reliability, average variance extracted (AVE) and maximum shared variance (MSV) were computed for each factor.",
            psy_sample_label(res, "CFA"), if (isTRUE(res$cfa$ordered)) "the WLSMV estimator on ordinal items" else "robust maximum likelihood (MLR)"),
    if (!is.null(res$validity)) "Convergent and concurrent validity were examined with Spearman correlations between factor scores (item means) and criterion measures, Holm-corrected across all tests.",
    if (!is.null(res$invariance) && is.null(res$invariance$error))
      sprintf("Measurement invariance across %s followed Wu and Estabrook (2016): configural, then equal thresholds, then equal thresholds and loadings (metric), then equal thresholds, loadings and intercepts (scalar). A step was rejected when dCFI <= %s and dRMSEA >= %s (Chen, 2007). Response categories with fewer than five respondents in a group were merged first.",
              res$group, .psy_f(PSY_RULES$dcfi, 3), .psy_f(PSY_RULES$drmsea, 3)),
    if (!is.null(res$group_diffs)) "Group means were compared with Welch t-tests and Cohen's d, Holm-adjusted across scores."
  )
}

#' Results paragraphs written from the numbers.
psy_results_text <- function(res) {
  e <- res$efa; g <- res$ega; st <- res$structure; cf <- res$cfa
  out <- character()
  if (!is.null(e))
    out <- c(out, sprintf("In sample 1 sampling adequacy was %s (KMO = %s; Bartlett's chi2(%d) = %s, p %s). The Kaiser criterion suggested %d factor%s and parallel analysis %d; the %d-factor solution was retained (Table 1).",
      if (e$kmo >= .8) "good" else if (e$kmo >= .6) "acceptable" else "poor", .psy_f(e$kmo), e$bartlett$df, formatC(e$bartlett$chisq, format = "f", digits = 2), .psy_p(e$bartlett$p),
      e$n_kaiser, if (e$n_kaiser == 1) "" else "s", e$n_parallel, e$nfactors))
  bs <- g$bootstrap
  out <- c(out, sprintf("In %s, EGA identified %d communit%s%s.%s", psy_sample_label(res, "EGA"), g$n_communities, if (g$n_communities == 1) "y" else "ies",
    if (isTRUE(st$efa_ega_agree)) ", and for the items that were kept the grouping matches the EFA" else "",
    if (!is.null(bs)) sprintf(" In %s %s bootstrap replicates the median number of dimensions was %s; structural consistency ranged from %s to %s and item stability from %s to %s.",
      format(g$boot_iter, big.mark = ","), g$boot_type, bs$median, .psy_f(min(g$dimensions$structural_consistency, na.rm = TRUE)),
      .psy_f(max(g$dimensions$structural_consistency, na.rm = TRUE)), .psy_f(min(g$items$stability, na.rm = TRUE)), .psy_f(max(g$items$stability, na.rm = TRUE))) else ""))
  if (!is.null(res$ega_alt))
    out <- c(out, sprintf("The sensitivity configuration (%s with %s communities) found %d communit%s%s.", res$ega_alt$model, tools::toTitleCase(res$ega_alt$algorithm), res$ega_alt$n_communities,
      if (res$ega_alt$n_communities == 1) "y" else "ies", if (res$ega_alt$n_communities == g$n_communities) ", matching the main solution" else ", which differs from the main solution and should be reported as such"))
  rem <- st$table$item[st$table$removed]
  out <- c(out, if (length(rem)) sprintf("%d item%s removed (%s), leaving %d items in %d factors.", length(rem), if (length(rem) == 1) " was" else "s were",
      paste(sprintf("%s: %s", rem, st$table$reason[st$table$removed]), collapse = "; "), length(st$keep), length(st$factors))
    else sprintf("No item was flagged; all %d items were kept in %d factors.", length(st$keep), length(st$factors)))
  if (is.null(cf)) {
    out <- c(out, "No confirmatory sample was set aside (the CFA share was 0), so the final structure has not been tested in independent data.")
    if (!is.null(res$robustness)) out <- c(out, psy_robustness_sentence(res$robustness))
    return(out)
  }
  ix <- cf$indices
  out <- c(out, sprintf("In %s the final model fitted %s (chi2(%d) = %s, p %s; SRMR = %s; RMSEA = %s [%s, %s]; CFI = %s; TLI = %s). Standardised loadings ranged from %s to %s. %s",
    psy_sample_label(res, "CFA"),
    if (ix["cfi"] >= .95 && ix["rmsea"] <= .06) "well" else if (ix["cfi"] >= .90 && ix["rmsea"] <= .08) "acceptably" else "poorly",
    ix["df"], formatC(ix["chisq"], format = "f", digits = 2), .psy_p(ix["p"]), .psy_f(ix["srmr"], 3), .psy_f(ix["rmsea"], 3), .psy_f(ix["rmsea_lo"], 3), .psy_f(ix["rmsea_hi"], 3),
    .psy_f(ix["cfi"], 3), .psy_f(ix["tli"], 3), .psy_f(min(cf$loadings$loading)), .psy_f(max(cf$loadings$loading)),
    sprintf("Alpha ranged from %s to %s and composite reliability from %s to %s; AVE %s MSV for every factor.", .psy_f(min(cf$reliability$alpha, na.rm = TRUE)), .psy_f(max(cf$reliability$alpha, na.rm = TRUE)),
      .psy_f(min(cf$reliability$composite_reliability)), .psy_f(max(cf$reliability$composite_reliability)), if (all(cf$reliability$discriminant_ok)) "exceeded" else "did not always exceed")))
  if (!is.null(res$robustness)) out <- c(out, psy_robustness_sentence(res$robustness))
  inv <- res$invariance
  if (!is.null(inv) && is.null(inv$error))
    out <- c(out, sprintf("Across %s (%s), invariance was supported up to the %s level. %s", res$group,
      paste(sprintf("%s n = %d", names(inv$n_per_group), as.integer(inv$n_per_group)), collapse = ", "), tolower(inv$highest_accepted),
      if (any(inv$table$decision %in% "Reject")) sprintf("The %s step was rejected (dCFI = %s, dRMSEA = %s). In the threshold-only model latent means are fixed, so large true group differences can show up here; read it together with the overall scalar-versus-configural change (dCFI = %s, dRMSEA = %s).",
        tolower(inv$table$step[which(inv$table$decision %in% "Reject")[1]]), .psy_f(inv$table$dCFI[which(inv$table$decision %in% "Reject")[1]], 3), .psy_f(inv$table$dRMSEA[which(inv$table$decision %in% "Reject")[1]], 3),
        .psy_f(inv$overall$dCFI, 3), .psy_f(inv$overall$dRMSEA, 3)) else "Every step met the criteria, so latent means can be compared across groups."))
  out
}
