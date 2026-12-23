#' @include helpers_ux_helpers.R
NULL

# Navigation config — single source of truth for the sidebar, Home page,
# command palette, page headers and status dots.
#
# Tab `value`s are unchanged from the original top-navbar layout (import,
# diagnostics, powercalc, estimation, ...) so module code and
# the shinytest2 workflow tests keep working untouched.

# needs: what must exist before the page is useful
#   "none" | "data" | "network" | "communities"
NAV_GROUPS <- list(
  list(
    id = "data", label = "Data",
    items = list(
      list(value = "import", label = "Import", icon = "upload", needs = "none",
           desc = "Load a dataset, choose which variables enter the network, and handle missing values.",
           short = "Load data & set up variables"),
      list(value = "diagnostics", label = "Check Data", icon = "clipboard-data", needs = "data",
           desc = "Inspect distributions, normality, redundant variables and correlations before estimating.",
           short = "Distributions, redundancy, correlations"),
      list(value = "powercalc", label = "Power & Sample Size", icon = "rulers", needs = "none",
           desc = "Check whether your sample is large enough for a stable network. Works before you have data.",
           short = "Is my sample big enough?")
    )
  ),
  list(
    id = "network", label = "Network",
    items = list(
      list(value = "estimation", label = "Estimate", icon = "diagram-3", needs = "data",
           desc = "Estimate the network: choose a method, tune it, and fit. Everything downstream builds on this.",
           short = "Fit the network"),
      list(value = "visualize", label = "Visualise", icon = "eye", needs = "network",
           desc = "Draw the network as an interactive or publication-quality figure, or as a heatmap.",
           short = "Interactive & publication plots"),
      list(value = "stability", label = "Stability", icon = "shield-check", needs = "network",
           desc = "Bootstrap the network to see how much you can trust its edges and centrality rankings.",
           short = "Bootstrap accuracy & CS-coefficient")
    )
  ),
  list(
    id = "analyse", label = "Analyse",
    items = list(
      list(value = "centrality", label = "Centrality", icon = "star", needs = "network",
           desc = "Find the most influential nodes: strength, expected influence, closeness, betweenness.",
           short = "Which nodes matter most?"),
      list(value = "communities", label = "Communities", icon = "grid", needs = "network",
           desc = "Detect or define clusters of tightly connected nodes (e.g. symptom domains).",
           short = "Clusters of nodes"),
      list(value = "bridge", label = "Bridge", icon = "link", needs = "communities",
           desc = "Identify nodes that connect different communities (comorbidity pathways).",
           short = "Nodes linking communities"),
      list(value = "predictability", label = "Predictability", icon = "bullseye", needs = "network",
           desc = "How much of each node's variance is explained by its neighbours (R²).",
           short = "Variance explained per node")
    )
  ),
  list(
    id = "models", label = "More models",
    items = list(
      list(value = "dag", label = "Directed (DAG)", icon = "diagram-2", needs = "data",
           desc = "Exploratory directed acyclic graphs via PC or bootstrap hill-climbing.",
           short = "Directed / causal-discovery graphs"),
      list(value = "moderation", label = "Moderated Networks", icon = "sliders", needs = "data",
           desc = "Networks whose edges depend on a moderator variable (mgm).",
           short = "Edges that depend on a moderator"),
      list(value = "relimp", label = "Relative Importance", icon = "arrow-up-right-circle", needs = "data",
           desc = "Directed-style importance network from relative-importance regression.",
           short = "Relative-importance network"),
      list(value = "temporal", label = "Networks Over Time", icon = "clock-history", needs = "data",
           desc = "Temporal, contemporaneous and between-persons networks from diary (mlVAR) or panel data (panel GVAR).",
           short = "Diary and panel networks"),
      list(value = "confirm", label = "Confirm a Network", icon = "check2-square", needs = "data",
           desc = "Test whether a network's structure holds in new data or in a hold-out half (confirmatory network modelling).",
           short = "Test the structure on new data"),
      list(value = "batch", label = "Batch", icon = "collection", needs = "data",
           desc = "Estimate one network per saved variable preset in one go, with shared settings.",
           short = "Many presets at once")
    )
  ),
  list(
    id = "psychometrics", label = "Psychometrics",
    items = list(
      list(value = "psychometrics", label = "EGA pipeline", icon = "clipboard2-check", needs = "data",
           desc = "Check a questionnaire's structure with factor analysis and network analysis side by side, confirm it, test validity and measurement invariance, and draft the write-up.",
           short = "EFA, EGA, CFA, invariance, validity")
    )
  ),
  list(
    id = "report", label = "Compare & Report",
    items = list(
      list(value = "comparison", label = "Compare Groups (NCT)", icon = "arrow-left-right", needs = "data",
           desc = "Compare networks across groups, datasets, or sub-networks with permutation tests.",
           short = "NCT & group comparison"),
      list(value = "report", label = "Report & Export", icon = "file-earmark-text", needs = "network",
           desc = "Download tables, figures, an APA-ready Word report, or a reproducibility bundle.",
           short = "Reports, tables, figures"),
      list(value = "decisionlog", label = "Decision Log", icon = "signpost-split", needs = "none",
           desc = "A running record of every methodological choice, with reporting-standards checks.",
           short = "Methods trail & compliance")
    )
  ),
  list(
    id = "learn", label = "Learn",
    items = list(
      list(value = "glossary", label = "Glossary", icon = "book", needs = "none",
           desc = "Plain-language definitions of every term used in the app.",
           short = "Key terms explained"),
      list(value = "references", label = "References", icon = "journal-bookmark", needs = "none",
           desc = "The methodological literature behind each analysis.",
           short = "Papers & reading list")
    )
  )
)

NAV_ITEMS <- unlist(lapply(NAV_GROUPS, function(g) lapply(g$items, function(it) { it$group <- g$label; it })),
                    recursive = FALSE)
names(NAV_ITEMS) <- vapply(NAV_ITEMS, `[[`, "", "value")

# Legacy / convenience aliases accepted by pn_navigate_to
NAV_ALIASES <- c(
  estimate = "estimation", estimation = "estimation",
  viz = "visualize", visualise = "visualize", visualize = "visualize",
  stab = "stability", cen = "centrality", comm = "communities",
  pred = "predictability", predict = "predictability",
  compare = "comparison", reporting = "report", rep = "report",
  power = "powercalc", diag = "diagnostics", moderated = "moderation",
  home = "home"
)

resolve_nav_target <- function(target) {
  target <- as.character(target %||% "")[1]
  if (target %in% c("home", names(NAV_ITEMS))) return(target)
  if (target %in% names(NAV_ALIASES)) return(unname(NAV_ALIASES[[target]]))
  NA_character_
}

NAV_NEEDS_HINT <- c(
  data        = "Import a dataset first.",
  network     = "Estimate a network first.",
  communities = "Detect or define communities first (Communities page)."
)

#' Pages that are pure reference material get no status dot.
NAV_NO_DOT <- c("glossary", "references")

#' Status of every navigation item, from the shared reactive state.
#' Returns a named character vector with one of:
#'   "done" | "stale" | "ready" | "locked"
nav_status <- function(rv) {
  has_data    <- !is.null(rv$data)
  has_network <- !is.null(rv$network_object)
  has_comm    <- !is.null(rv$community_membership)
  est_id      <- rv$estimation_id %||% 0L

  is_stale <- function(field) {
    v <- rv[[field]]
    !is.null(v) && !identical(as.integer(v), as.integer(est_id))
  }

  st <- vapply(NAV_ITEMS, function(it) {
    unlocked <- switch(it$needs,
      none = TRUE, data = has_data, network = has_network,
      communities = has_network && has_comm, TRUE)
    if (!unlocked) "locked" else "ready"
  }, "")

  mark <- function(value, done, stale = FALSE) {
    if (isTRUE(done) && st[[value]] != "locked") st[[value]] <<- if (isTRUE(stale)) "stale" else "done"
  }
  mark("import",         has_data)
  mark("estimation",     has_network)
  mark("stability",      !is.null(rv$boot_accuracy) || !is.null(rv$cs_coefficients), is_stale("stability_est_id"))
  mark("centrality",     !is.null(rv$centrality_df),       is_stale("centrality_est_id"))
  mark("communities",    has_comm,                          is_stale("communities_est_id"))
  mark("bridge",         !is.null(rv$bridge_result),        is_stale("bridge_est_id"))
  mark("predictability", !is.null(rv$r2_values),            is_stale("predictability_est_id"))
  mark("dag",            !is.null(rv$dag_object))
  mark("psychometrics",  !is.null(rv$psy_result))
  mark("batch",          length(rv$batch_networks %||% list()) > 0)
  mark("decisionlog",    length(rv$decision_log %||% list()) > 0)
  # Pages whose output is a view rather than a stored result count as done once
  # they have been opened (while unlocked): reviewing IS the task on those pages.
  visited <- as.character(rv$visited %||% character(0))
  for (v in c("diagnostics", "visualize", "powercalc", "moderation", "relimp", "comparison", "report")) {
    mark(v, v %in% visited)
  }
  st
}

#' Consistent page header used at the top of every module page.
#' Replaces the old numbered `h4("Step N — ...")`.
page_header <- function(value, title = NULL, desc = NULL) {
  it <- NAV_ITEMS[[value]]
  title <- title %||% it$label
  desc  <- desc  %||% it$desc

  div(
    class = "cl-page-header",
    div(
      class = "cl-page-header-icon",
      if (!is.null(it)) bsicons::bs_icon(it$icon)
    ),
    div(
      class = "cl-page-header-text",
      tags$h1(class = "cl-page-title", title),
      tags$p(class = "cl-page-desc", desc)
    )
  )
}
