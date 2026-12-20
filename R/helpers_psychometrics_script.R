#' @include helpers_psychometrics_output.R
NULL

#' A standalone R script that repeats the scale-validation analysis with the
#' packages behind it (psych, EGAnet, lavaan, semTools), no Cleome needed.
#' `res` is the stored workflow result; `items` the item columns.
psy_replication_script <- function(res, items = res$items) {
  q <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
  v <- function(x) paste0("c(", paste(q(x), collapse = ", "), ")")
  fac <- res$structure$factors
  model <- paste(vapply(names(fac), function(f) sprintf('  %s =~ %s', f, paste(fac[[f]], collapse = " + ")), ""), collapse = "\n")
  g <- res$group
  props <- res$n[c("EFA", "EGA", "CFA")] / res$n[["all"]]
  c(
    "# EGA pipeline: EFA + EGA + CFA + invariance (Anyan et al., 2026 workflow)",
    "# Written by Cleome. Put your data in `dat` (one row per person) before running.",
    "library(psych); library(EGAnet); library(lavaan); library(semTools)",
    "",
    "# dat <- read.csv(\"your_data.csv\")",
    sprintf("items <- %s", v(items)),
    "dat   <- dat[complete.cases(dat[items]), ]",
    sprintf("set.seed(%d)", res$seed),
    "",
    "# ---- 1. split into EFA / EGA / CFA samples ----------------------------------",
    sprintf("props  <- c(EFA = %s, EGA = %s, CFA = %s)", format(round(props[1], 3)), format(round(props[2], 3)), format(round(props[3], 3))),
    if (!is.null(res$strata)) sprintf("strata <- dat[[%s]]", q(res$strata)) else "strata <- rep(1, nrow(dat))",
    "sample_id <- rep(NA_character_, nrow(dat))",
    "for (s in unique(strata)) {",
    "  i <- sample(which(strata == s)); cuts <- round(cumsum(props) * length(i)); from <- 1",
    "  for (k in seq_along(props)) { if (cuts[k] >= from) sample_id[i[from:cuts[k]]] <- names(props)[k]; from <- cuts[k] + 1 }",
    "}",
    "s1 <- dat[sample_id == \"EFA\", ]; s2 <- dat[sample_id == \"EGA\", ]; s3 <- dat[sample_id == \"CFA\", ]",
    "",
    "# ---- 2. exploratory factor analysis (sample 1) -------------------------------",
    sprintf("R1 <- %s", if (res$efa$correlation == "polychoric") "psych::polychoric(s1[items])$rho" else "cor(s1[items])"),
    "KMO(R1); cortest.bartlett(R1, n = nrow(s1))",
    sprintf("pa <- fa.parallel(s1[items], cor = %s, fa = \"fa\", fm = \"wls\")", if (res$efa$correlation == "polychoric") '"poly"' else '"cor"'),
    sprintf("efa <- fa(R1, nfactors = %d, n.obs = nrow(s1), fm = \"wls\", rotate = \"promax\")", res$efa$nfactors),
    "print(efa$loadings, cutoff = .30)",
    "",
    "# ---- 3. exploratory graph analysis (sample 2) ---------------------------------",
    sprintf("ega  <- EGA(s2[items], model = %s, algorithm = %s, plot.EGA = FALSE)", q(res$ega$model), q(res$ega$algorithm)),
    if (res$ega$boot_iter > 0) c(
      sprintf("boot <- bootEGA(s2[items], iter = %d, model = %s, algorithm = %s, type = %s, seed = %d)", res$ega$boot_iter, q(res$ega$model), q(res$ega$algorithm), q(res$ega$boot_type), res$seed),
      "dimensionStability(boot)                     # structural consistency and item stability"),
    "net.loads(ega)$std                           # network loadings",
    if (!is.null(res$ega_alt)) sprintf("ega_alt <- EGA(s2[items], model = %s, algorithm = %s, plot.EGA = FALSE)   # sensitivity", q(res$ega_alt$model), q(res$ega_alt$algorithm)),
    "",
    "# ---- 4. final structure (items flagged by the EFA or the EGA are removed) -----",
    sprintf("model <- '\n%s\n'", model),
    "",
    "# ---- 5. confirmatory factor analysis (sample 3) --------------------------------",
    sprintf("its <- %s", v(unique(unlist(fac)))),
    sprintf("fit <- cfa(model, data = s3, ordered = %s, estimator = %s, std.lv = TRUE)", if (isTRUE(res$cfa$ordered)) "its" else "FALSE", if (isTRUE(res$cfa$ordered)) '"WLSMV"' else '"MLR"'),
    "fitMeasures(fit, c(\"chisq.scaled\", \"df.scaled\", \"pvalue.scaled\", \"srmr\", \"rmsea.scaled\", \"cfi.scaled\", \"tli.scaled\"))",
    "standardizedSolution(fit)",
    "",
    "# ---- 6. scores and validity ---------------------------------------------------",
    paste0(vapply(names(fac), function(f) sprintf("s3$%s <- rowMeans(s3[%s])", f, v(fac[[f]])), ""), collapse = "\n"),
    "s3$Total <- rowMeans(s3[its])",
    if (length(res$criteria_map)) c(
      sprintf("criteria <- %s", v(unname(res$criteria_map))),
      sprintf("for (f in c(%s, \"Total\")) for (cr in criteria)", paste(q(names(fac)), collapse = ", ")),
      "  print(c(f, cr, round(cor(s3[[f]], s3[[cr]], method = \"spearman\", use = \"pairwise.complete.obs\"), 3)))"),
    "",
    if (!is.null(g)) c(
      "# ---- 7. measurement invariance (Wu & Estabrook, 2016) ----------------------------",
      sprintf("s3$grp <- factor(s3[[%s]])", q(g)),
      "steps <- list(configural = \"\", thresholds = \"thresholds\", metric = c(\"thresholds\", \"loadings\"), scalar = c(\"thresholds\", \"loadings\", \"intercepts\"))",
      "# Merge response categories with fewer than 5 people in a group first, or lavaan cannot fit the threshold model.",
      "inv <- lapply(steps, function(ge) {",
      "  syn <- measEq.syntax(configural.model = model, data = s3, ordered = its, parameterization = \"theta\", ID.fac = \"std.lv\",",
      "                       ID.cat = \"Wu.Estabrook.2016\", group = \"grp\", group.equal = ge)",
      "  cfa(as.character(syn), data = s3, group = \"grp\", ordered = its, estimator = \"WLSMV\", parameterization = \"theta\")",
      "})",
      "sapply(inv, fitMeasures, c(\"cfi.scaled\", \"rmsea.scaled\"))   # reject a step when dCFI <= -.005 and dRMSEA >= .010"
    )
  ) |> unlist() |> as.character() |> paste(collapse = "\n")
}
