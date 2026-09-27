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
