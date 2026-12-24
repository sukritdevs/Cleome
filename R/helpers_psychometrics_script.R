#' @include helpers_psychometrics_output.R
NULL

#' A standalone R script that repeats the EGA-pipeline analysis with the
#' packages behind it (psych, EGAnet, lavaan, semTools), no Cleome needed.
#' Only the stages that were run appear (a stage whose share was 0 is skipped).
#' `res` is the stored workflow result; `items` the item columns.
psy_replication_script <- function(res, items = res$items) {
  q <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
  v <- function(x) paste0("c(", paste(q(x), collapse = ", "), ")")
  fac <- res$structure$factors
  model <- paste(vapply(names(fac), function(f) sprintf('  %s =~ %s', f, paste(fac[[f]], collapse = " + ")), ""), collapse = "\n")
  g <- res$group
  has_efa <- !is.null(res$efa); has_cfa <- !is.null(res$cfa)
  props <- res$n[c("EFA", "EGA", "CFA")] / res$n[["all"]]
  props <- props[props > 0]
  stages <- c(if (has_efa) "EFA", "EGA", if (has_cfa) c("CFA", if (!is.null(g)) "invariance"))
  samples <- c(if (has_efa) 's1 <- dat[sample_id == "EFA", ]', 's2 <- dat[sample_id == "EGA", ]', if (has_cfa) 's3 <- dat[sample_id == "CFA", ]')
  c(
    sprintf("# EGA pipeline: %s (Anyan et al., 2026 workflow)", paste(stages, collapse = " + ")),
    "# Written by Cleome. Put your data in `dat` (one row per person) before running.",
    "library(psych); library(EGAnet); library(lavaan); library(semTools)",
    "",
    "# dat <- read.csv(\"your_data.csv\")",
    sprintf("items <- %s", v(items)),
    "dat   <- dat[complete.cases(dat[items]), ]",
    sprintf("set.seed(%d)", res$seed),
    "",
    sprintf("# ---- 1. split into %s samples ----------------------------------", paste(names(props), collapse = " / ")),
    sprintf("props  <- c(%s)", paste(sprintf("%s = %s", names(props), format(round(props, 3))), collapse = ", ")),
    if (!is.null(res$strata)) sprintf("strata <- dat[[%s]]", q(res$strata)) else "strata <- rep(1, nrow(dat))",
    "sample_id <- rep(NA_character_, nrow(dat))",
    "for (s in unique(strata)) {",
    "  i <- sample(which(strata == s)); cuts <- round(cumsum(props) * length(i)); from <- 1",
    "  for (k in seq_along(props)) { if (cuts[k] >= from) sample_id[i[from:cuts[k]]] <- names(props)[k]; from <- cuts[k] + 1 }",
    "}",
    paste(samples, collapse = "; "),
    "",
    if (has_efa) c(
      "# ---- 2. exploratory factor analysis (sample 1) -------------------------------",
      sprintf("R1 <- %s", if (res$efa$correlation == "polychoric") "psych::polychoric(s1[items])$rho" else "cor(s1[items])"),
      "KMO(R1); cortest.bartlett(R1, n = nrow(s1))",
      sprintf("pa <- fa.parallel(s1[items], cor = %s, fa = \"fa\", fm = \"wls\")", if (res$efa$correlation == "polychoric") '"poly"' else '"cor"'),
      sprintf("efa <- fa(R1, nfactors = %d, n.obs = nrow(s1), fm = \"wls\", rotate = \"promax\")", res$efa$nfactors),
      "print(efa$loadings, cutoff = .30)",
      ""),
    sprintf("# ---- %s. exploratory graph analysis (sample 2) ---------------------------------", if (has_efa) "3" else "2"),
    sprintf("ega  <- EGA(s2[items], model = %s, algorithm = %s, plot.EGA = FALSE)", q(res$ega$model), q(res$ega$algorithm)),
    if (res$ega$boot_iter > 0) c(
      sprintf("boot <- bootEGA(s2[items], iter = %d, model = %s, algorithm = %s, type = %s, seed = %d)", res$ega$boot_iter, q(res$ega$model), q(res$ega$algorithm), q(res$ega$boot_type), res$seed),
      "dimensionStability(boot)                     # structural consistency and item stability"),
    "net.loads(ega)$std                           # network loadings",
    if (!is.null(res$ega_alt)) sprintf("ega_alt <- EGA(s2[items], model = %s, algorithm = %s, plot.EGA = FALSE)   # sensitivity", q(res$ega_alt$model), q(res$ega_alt$algorithm)),
    "",
    sprintf("# ---- %s. final structure (%s) -----", if (has_efa) "4" else "3",
            if (has_efa) "items flagged by the EFA or the EGA are removed" else "items with an unstable or weak EGA placement are removed"),
    sprintf("model <- '\n%s\n'", model),
    "",
    if (has_cfa) c(
      sprintf("# ---- %s. confirmatory factor analysis (sample 3) --------------------------------", if (has_efa) "5" else "4"),
      sprintf("its <- %s", v(unique(unlist(fac)))),
      sprintf("fit <- cfa(model, data = s3, ordered = %s, estimator = %s, std.lv = TRUE)", if (isTRUE(res$cfa$ordered)) "its" else "FALSE", if (isTRUE(res$cfa$ordered)) '"WLSMV"' else '"MLR"'),
      "fitMeasures(fit, c(\"chisq.scaled\", \"df.scaled\", \"pvalue.scaled\", \"srmr\", \"rmsea.robust\", \"cfi.robust\", \"tli.robust\"))   # robust indices (Savalei, 2018, 2021)",
      "standardizedSolution(fit)",
      "",
      sprintf("# ---- %s. scores and validity ---------------------------------------------------", if (has_efa) "6" else "5"),
      paste0(vapply(names(fac), function(f) sprintf("s3$%s <- rowMeans(s3[%s])", f, v(fac[[f]])), ""), collapse = "\n"),
      "s3$Total <- rowMeans(s3[its])",
      if (length(res$criteria_map)) c(
        sprintf("criteria <- %s", v(unname(res$criteria_map))),
        sprintf("for (f in c(%s, \"Total\")) for (cr in criteria)", paste(q(names(fac)), collapse = ", ")),
        "  print(c(f, cr, round(cor(s3[[f]], s3[[cr]], method = \"spearman\", use = \"pairwise.complete.obs\"), 3)))"),
      "",
      if (!is.null(g)) c(
        sprintf("# ---- %s. measurement invariance (Wu & Estabrook, 2016) ----------------------------", if (has_efa) "7" else "6"),
        sprintf("s3$grp <- factor(s3[[%s]])", q(g)),
        "steps <- list(configural = \"\", thresholds = \"thresholds\", metric = c(\"thresholds\", \"loadings\"), scalar = c(\"thresholds\", \"loadings\", \"intercepts\"))",
        "# Merge response categories with fewer than 5 people in a group first, or lavaan cannot fit the threshold model.",
        "inv <- lapply(steps, function(ge) {",
        "  syn <- measEq.syntax(configural.model = model, data = s3, ordered = its, parameterization = \"theta\", ID.fac = \"std.lv\",",
        "                       ID.cat = \"Wu.Estabrook.2016\", group = \"grp\", group.equal = ge)",
        "  cfa(as.character(syn), data = s3, group = \"grp\", ordered = its, estimator = \"WLSMV\", parameterization = \"theta\")",
        "})",
        "sapply(inv, fitMeasures, c(\"cfi.robust\", \"rmsea.robust\"))   # reject a step when dCFI <= -.005 and dRMSEA >= .010"
      )
    ) else "# (no confirmatory sample was set aside, so the structure above has not been tested in independent data)"
  ) |> unlist() |> as.character() |> paste(collapse = "\n")
}
