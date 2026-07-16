# ─────────────────────────────────────────────────────────────────────────────
# Cleome — A Network Analysis Tool
# Psychological Network Analysis Platform — R + Shiny
# ─────────────────────────────────────────────────────────────────────────────

# ── Package check & auto-install (must run before any library() call) ─────────
source("R/setup/packages.R", local = FALSE)

# ── Shared utilities (must come before modules) ───────────────────────────────
source("R/utils.R")

# ── Dependencies ──────────────────────────────────────────────────────────────
library(shiny)
library(bslib)
library(shinyWidgets)
library(shinyjs)
library(shinyFeedback)
library(DT)
library(ggplot2)
library(visNetwork)
library(colourpicker)
library(corrplot)
library(qgraph)
library(bootnet)
library(EGAnet)
library(igraph)
library(networktools)
library(mgm)
library(IsingFit)
library(mice)
library(rio)
library(openxlsx)
library(rmarkdown)
library(glue)
library(patchwork)
library(svglite)
library(bsicons)
library(future)
library(promises)

# Optional — load quietly; methods that need them check availability
suppressPackageStartupMessages({
  tryCatch(library(NetworkComparisonTest), error = function(e) NULL)
  tryCatch(library(BGGM),                 error = function(e) NULL)
  tryCatch(library(leiden),               error = function(e) NULL)
  tryCatch(library(zip),                  error = function(e) NULL)
  tryCatch(library(MASS),                 error = function(e) NULL)
  tryCatch(library(missForest),           error = function(e) NULL)
})

# ── Parallel computing setup ──────────────────────────────────────────────────
# Use all available cores minus 1 (leave one for the OS / Shiny session).
# This is read by every bootnet/EGAnet call via rv$n_cores.
# Use logical (hyperthreaded) core count; keep 2 threads for OS + main session.
# For Ryzen 7 7840HS: 16 logical -> 14 workers (vs 7 with physical-only).
.n_cores_logical  <- parallel::detectCores(logical = TRUE)
.n_cores_physical <- parallel::detectCores(logical = FALSE)
.n_cores          <- max(1L, .n_cores_logical - 2L)
message(sprintf("[Cleome] CPU: %d physical / %d logical cores -> using %d workers",
                .n_cores_physical, .n_cores_logical, .n_cores))

# One async worker is enough — bootstrap parallelism runs inside the worker
# via bootnet's own nCores argument, keeping future's pool lightweight.
future::plan(multisession, workers = 1L)

# ── Source modules & helpers ──────────────────────────────────────────────────
source("R/helpers/ux_helpers.R")
source("R/helpers/info_panels.R")
source("R/helpers/citations.R")
source("R/helpers/misconceptions.R")
source("R/helpers/decision_log.R")
source("R/helpers/apa_export.R")
source("R/helpers/variable_presets.R")
source("R/helpers/network_estimation_core.R")
source("R/helpers/download_naming.R")
source("R/helpers/result_importance.R")
source("R/modules/mod_import.R")
source("R/modules/mod_diagnostics.R")
source("R/modules/mod_estimation.R")
source("R/modules/mod_visualization.R")
source("R/modules/mod_centrality.R")
source("R/modules/mod_stability.R")
source("R/modules/mod_communities.R")
source("R/modules/mod_bridge.R")
source("R/modules/mod_predictability.R")
source("R/modules/mod_comparison.R")
source("R/modules/mod_reporting.R")
source("R/modules/mod_decisionlog.R")

# ── Inline UI helpers (must be defined before ui) ────────────────────────────
#' Render one term's citation line(s) as hyperlinked <a> tags pulled from the
#' centralised REFS list (R/helpers/citations.R) — the same source used for
#' every in-app citation, so glossary links stay consistent with the rest of
#' the app rather than duplicating URLs.
.glossary_citation_line <- function(keys) {
  keys <- intersect(keys, names(REFS))
  if (length(keys) == 0) return(NULL)
  links <- lapply(seq_along(keys), function(i) {
    ref <- REFS[[keys[i]]]
    tagList(
      if (is.na(ref[2])) tags$span(ref[1]) else tags$a(ref[1], href = ref[2], target = "_blank", rel = "noopener"),
      if (i < length(keys)) "; " else NULL
    )
  })
  div(class = "small text-muted mt-2", tags$b("See: "), tagList(links))
}

glossaryUI_inline <- function() {
  # Each entry: definition text + one or more REFS keys (R/helpers/citations.R)
  # cited as the source/authority for that definition. Grouped into the same
  # conceptual sections used across the app's Steps 3-11.
  groups <- list(
    "Network Estimation" = list(
      "Edge weight" = list(
        def  = "A number representing the strength of a connection between two nodes in the network. In partial correlation networks, edge weights are partial correlations (ranging from -1 to +1); in Ising models they are log-odds ratios.",
        keys = c("epskamp_tutorial", "epskamp_qgraph")
      ),
      "Partial correlation" = list(
        def  = "The correlation between two variables after statistically controlling for all other variables in the network. This is what EBICglasso estimates for continuous data.",
        keys = c("epskamp_tutorial")
      ),
      "Regularisation (LASSO)" = list(
        def  = "A mathematical technique that shrinks weak or uncertain edges to exactly zero to produce a sparse, more interpretable and more replicable network. LASSO (least absolute shrinkage and selection operator) is the regularisation method used in EBICglasso via the graphical lasso algorithm.",
        keys = c("friedman_glasso")
      ),
      "EBIC / EBICglasso" = list(
        def  = "Extended Bayesian Information Criterion — a statistical criterion used to select the best-fitting sparse network from many candidate regularisation strengths. The gamma (hyperparameter) controls how strongly EBIC penalises model complexity; gamma = 0.5 is conservative (sparser), gamma = 0 is equivalent to ordinary BIC.",
        keys = c("foygel_ebic", "friedman_glasso")
      ),
      "GGM" = list(
        def  = "Gaussian Graphical Model — the class of network models that estimates partial correlations between continuous variables, assuming multivariate normality (or a nonparanormal transformation thereof).",
        keys = c("epskamp_tutorial", "friedman_glasso")
      ),
      "Ising model" = list(
        def  = "A network model for binary data in which edges represent conditional log-odds-ratios between pairs of binary variables, estimated via logistic regression (IsingFit).",
        keys = c("van_borkulo_ising")
      ),
      "Mixed Graphical Model (MGM)" = list(
        def  = "A network model that can jointly estimate edges among variables of different types (continuous, binary, categorical, ordinal) within a single network.",
        keys = c("haslbeck_mgm")
      ),
      "Bayesian GGM (BGGM)" = list(
        def  = "A Bayesian alternative to EBICglasso for estimating Gaussian Graphical Models, which yields posterior edge-inclusion probabilities and credible intervals rather than a single regularised point estimate.",
        keys = c("williams_bggm")
      ),
      "Limitations of penalised-likelihood networks" = list(
        def  = "A body of methodological critique showing that EBICglasso networks can be sensitive to sample size, tuning-parameter choice, and can under- or over-select edges in ways that affect downstream centrality/community results — a reason to always accompany a network with a bootstrap stability analysis (Step 5).",
        keys = c("williams_limits", "williams_rast")
      )
    ),

    "Centrality" = list(
      "Centrality" = list(
        def  = "A family of measures that quantify how important/central a node is within the network. Different measures capture different aspects of importance (direct connections vs. indirect paths vs. shortest-path position) and do not always agree with one another.",
        keys = c("opsahl_centrality", "bringmann_centrality")
      ),
      "Strength" = list(
        def  = "The sum of absolute edge weights connected to a node. The most stable and most commonly recommended centrality measure for psychological networks.",
        keys = c("opsahl_centrality")
      ),
      "Expected Influence (1-step)" = list(
        def  = "Like strength, but preserving the sign of edges rather than taking absolute values. Nodes with many negative connections can have low or negative expected influence even with many strong edges — proposed as more clinically meaningful than strength in networks containing negative edges.",
        keys = c("robinaugh_ei")
      ),
      "Expected Influence (2-step)" = list(
        def  = "Extends 1-step Expected Influence to include the influence propagated through neighbours-of-neighbours. Relies on stronger propagation assumptions and should be interpreted with more caution than 1-step EI.",
        keys = c("robinaugh_ei")
      ),
      "Betweenness / Closeness centrality" = list(
        def  = "Measures based on shortest paths through the network (how often a node lies on the shortest path between others; how close a node is to all others). Shown to be poorly stable/replicable in typical psychology-sized datasets and only recommended when CS >= 0.50 and N > 500.",
        keys = c("bringmann_centrality")
      )
    ),

    "Stability & Bootstrapping" = list(
      "Bootstrap (nonparametric)" = list(
        def  = "A statistical resampling method that re-estimates the network on many resampled versions of the observed data (sampling rows with replacement) to quantify sampling uncertainty — used for edge-weight confidence intervals (Step 5, Tab 1).",
        keys = c("epskamp_bootnet")
      ),
      "Case-dropping bootstrap" = list(
        def  = "A bootstrap variant that re-estimates the network after progressively dropping a random subset of participants (rather than resampling rows), used specifically to assess how stable centrality rankings are as sample size shrinks (Step 5, Tab 3) — the basis of the CS-coefficient.",
        keys = c("epskamp_bootnet")
      ),
      "CS-coefficient" = list(
        def  = "Correlation Stability coefficient — the largest proportion of participants that can be dropped (via the case-dropping bootstrap) while the correlation between original and subsample centrality rankings remains >= 0.70 on average. CS >= 0.25 is the conventional minimum for interpreting a centrality ranking; CS >= 0.50 is preferred.",
        keys = c("epskamp_bootnet")
      ),
      "Edge-weight accuracy / edge-difference test" = list(
        def  = "The bootstrapped 95% confidence interval around each edge weight (accuracy), and the associated pairwise test of whether two edges' bootstrap distributions differ significantly (difference test) — the two outputs of Step 5, Tab 1/2.",
        keys = c("epskamp_bootnet")
      )
    ),

    "Community Detection" = list(
      "Modularity" = list(
        def  = "A measure of how clearly a network separates into communities/modules. Higher modularity indicates denser within-community connections relative to between-community connections.",
        keys = c("blondel_louvain")
      ),
      "Walktrap" = list(
        def  = "A community detection algorithm based on short random walks through the network (walks tend to stay within a community). The default and most widely used algorithm in psychological network analysis.",
        keys = c("pons_walktrap")
      ),
      "Louvain algorithm" = list(
        def  = "A fast, modularity-maximising community detection algorithm that iteratively groups and re-groups nodes to greedily improve overall modularity.",
        keys = c("blondel_louvain")
      ),
      "Leiden algorithm" = list(
        def  = "An improvement on Louvain that additionally guarantees every detected community is internally well-connected (Louvain can occasionally produce disconnected or poorly-connected communities).",
        keys = c("traag_leiden")
      ),
      "EGA (Exploratory Graph Analysis)" = list(
        def  = "A method that applies community detection (typically walktrap) to a GGM to identify psychological dimensions — proposed as a network-based alternative to exploratory factor analysis.",
        keys = c("golino_ega")
      ),
      "Bootstrap EGA stability" = list(
        def  = "A bootstrap procedure (analogous to Step 5's network bootstraps) that quantifies how often each variable is assigned to the same EGA-detected dimension across resamples, yielding a per-item stability proportion.",
        keys = c("christensen_ega_stability")
      ),
      "Goldbricker / Unique Variable Analysis" = list(
        def  = "A redundancy-detection procedure (EGAnet) that flags variable pairs whose bivariate correlations with all other variables are so similar (by default, too-similar for > 75% of comparisons) that they may be statistically redundant / measuring the same construct twice — commonly used with a correlation threshold around r > 0.90 for the pair itself.",
        keys = c("christensen_goldbricker")
      )
    ),

    "Bridge & Predictability" = list(
      "Bridge centrality" = list(
        def  = "A family of centrality measures (bridge strength, bridge expected influence, bridge betweenness, bridge closeness) that quantify how strongly a node connects to nodes in OTHER communities rather than its own. Proposed as a way to identify transdiagnostic/comorbidity-relevant symptoms, but — like all centrality measures — requires bootstrap stability validation before being over-interpreted as an intervention target.",
        keys = c("jones_bridge")
      ),
      "Predictability (R²)" = list(
        def  = "For each node, the proportion of its variance explained by all of its neighbouring nodes in the network via nodewise regression — indicates how self-contained vs. externally-driven a given symptom's variance is within the measured system.",
        keys = c("haslbeck_predictability")
      )
    ),

    "Network Comparison (NCT)" = list(
      "NCT (Network Comparison Test)" = list(
        def  = "A permutation-based statistical test for whether two (or more) networks differ significantly on: global strength invariance (overall connectivity), network structure invariance (the pattern of edge weights), and/or specific individual edges.",
        keys = c("van_borkulo_nct")
      ),
      "Global Strength Invariance" = list(
        def  = "The NCT sub-test of whether the sum of absolute edge weights (overall connectivity) differs significantly between two networks/groups.",
        keys = c("van_borkulo_nct")
      ),
      "Network Structure Invariance" = list(
        def  = "The NCT sub-test (based on the maximum edge-weight difference statistic) of whether the overall pattern of edge weights differs significantly between two networks/groups, independent of global strength.",
        keys = c("van_borkulo_nct")
      ),
      "Holm correction" = list(
        def  = "A sequential, step-down multiple-comparison correction applied when testing many individual edges for group differences (less conservative than a flat Bonferroni correction while still controlling the family-wise error rate).",
        keys = c("holm_correction")
      )
    ),

    "DAG / Causal Discovery" = list(
      "DAG (Directed Acyclic Graph)" = list(
        def  = "A network in which edges are directed (A → B) and no cycles are permitted, representing a hypothesised causal structure rather than the undirected, purely associational structure estimated by a GGM/Ising/MGM network.",
        keys = c("spirtes_glymour_scheines", "ryan_causal_network")
      ),
      "PC algorithm" = list(
        def  = "A constraint-based causal discovery algorithm that starts from a fully connected graph and iteratively removes edges between variable pairs found conditionally independent, then orients the remaining edges wherever the data allow — edges left unoriented reflect genuine directional ambiguity, not omission.",
        keys = c("kalisch_buhlmann_pc")
      ),
      "Hill-climbing (score-based structure learning)" = list(
        def  = "A greedy search algorithm that adds, removes, or reverses single edges to maximise a model-fit score (e.g. BIC), searching directly over possible DAG structures rather than testing conditional independencies.",
        keys = c("scutari_bnlearn")
      ),
      "Bootstrap-averaged DAG / arc strength" = list(
        def  = "A procedure that refits hill-climbing on many bootstrap resamples of the data, then averages the resulting per-arc existence and direction probabilities into a single consensus DAG — the field-standard practice for psychopathology DAG analyses, also used for this app's arrow-thickness figures.",
        keys = c("briganti_bayesian_networks_tutorial", "ganai_autism_psychosis_dag")
      ),
      "Directional probability" = list(
        def  = "In a bootstrap-averaged DAG, the proportion of bootstrap resamples in which a given arc, given that it exists, points in the shown direction rather than the reverse.",
        keys = c("scutari_bnlearn", "ganai_autism_psychosis_dag")
      ),
      "Scutari-Nagarajan optimal threshold" = list(
        def  = "A data-driven method for choosing the minimum bootstrap-strength cutoff above which an arc is retained in the final averaged DAG, rather than relying on an arbitrary fixed percentage.",
        keys = c("scutari_nagarajan_threshold")
      )
    ),

    "Missing Data" = list(
      "Missing data mechanisms (MCAR / MAR / MNAR)" = list(
        def  = "Missing Completely At Random (missingness unrelated to any data), Missing At Random (missingness explained by other observed variables), and Missing Not At Random (missingness related to the unobserved value itself) — the mechanism assumed determines which handling method (listwise deletion vs. multiple imputation) is appropriate.",
        keys = c("little_mcar", "graham_missing", "little_rubin")
      ),
      "Multiple imputation (MICE)" = list(
        def  = "Multivariate Imputation by Chained Equations — generates several plausible completed datasets by iteratively regressing each incomplete variable on the others, then pools results across the completed datasets (Rubin's rules) to reflect imputation uncertainty.",
        keys = c("van_buuren_mice", "sterne_mice")
      ),
      "CART imputation" = list(
        def  = "A MICE variant that uses classification/regression trees instead of parametric regression for each variable's imputation model — better able to capture non-linear relationships and interaction effects than default parametric MICE.",
        keys = c("doove_cart")
      )
    ),

    "Assumptions & Critical Perspectives" = list(
      "Ergodicity" = list(
        def  = "The assumption that group-level (between-person) statistical patterns generalise to individual-level (within-person, over-time) dynamics. Formally requires the process to be stationary and every individual to share the same dynamics — an assumption frequently violated in psychological data.",
        keys = c("molenaar_ergodicity", "fisher_idiographic")
      ),
      "Idiographic vs. nomothetic" = list(
        def  = "Idiographic approaches model a single individual's own dynamics over time; nomothetic approaches model group-level patterns across many individuals at one time point (what every cross-sectional network in this app produces). The two do not necessarily generalise to one another (see Ergodicity).",
        keys = c("molenaar_ergodicity")
      ),
      "Cross-lagged panel model critique" = list(
        def  = "A methodological critique showing that the traditional cross-lagged panel model conflates between-person and within-person effects, motivating within-person-centred alternatives — relevant context for why this app's cross-sectional networks cannot support within-person causal claims.",
        keys = c("hamaker_clpm")
      ),
      "Replicability of network structures" = list(
        def  = "Empirical work showing that estimated network structures, centrality rankings, and communities can vary considerably across samples/replications of nominally the same construct, motivating routine bootstrap stability checks (Step 5) rather than treating a single estimated network as ground truth.",
        keys = c("forbes_replication", "fried_cramer")
      ),
      "Network theory of psychopathology" = list(
        def  = "The theoretical framework motivating this whole approach: psychological disorders are conceptualised as causal systems of interacting symptoms (nodes) rather than reflections of a single latent common-cause variable.",
        keys = c("borsboom_theory", "borsboom_comorbidity", "fried_moving")
      )
    )
  )

  div(
    h4("Glossary of Key Terms"),
    p(class = "text-muted small",
      "Every definition below is drawn from, or attributed to, the methodological source(s) linked under “See:” — the same reference list used throughout the app (see the References tab for the full list)."),
    lapply(names(groups), function(section) {
      terms <- groups[[section]]
      tagList(
        h5(class = "mt-4 mb-2 text-primary", section),
        div(
          class = "accordion mb-2",
          id    = paste0("glossary_acc_", gsub("[^a-zA-Z0-9]", "_", section)),
          lapply(names(terms), function(term) {
            safe_id <- paste0("g_", gsub("[^a-zA-Z0-9]", "_", section), "_", gsub("[^a-zA-Z0-9]", "_", term))
            entry <- terms[[term]]
            div(
              class = "accordion-item",
              tags$h2(
                class = "accordion-header",
                tags$button(
                  class = "accordion-button collapsed",
                  `data-bs-toggle` = "collapse",
                  `data-bs-target` = paste0("#", safe_id),
                  tags$b(term)
                )
              ),
              div(
                id    = safe_id,
                class = "accordion-collapse collapse",
                `data-bs-parent` = paste0("#glossary_acc_", gsub("[^a-zA-Z0-9]", "_", section)),
                div(class = "accordion-body text-secondary",
                    entry$def,
                    .glossary_citation_line(entry$keys))
              )
            )
          })
        )
      )
    })
  )
}

#' One reference-list <li>, pulled from the centralised REFS list so the
#' References tab can never drift out of sync with the DOI/URL actually used
#' elsewhere in the app (Glossary, Decision Log, in-module citations).
.ref_li <- function(key) {
  ref <- REFS[[key]]
  if (is.null(ref)) return(NULL)
  tags$li(if (is.na(ref[2])) tags$span(ref[1]) else tags$a(ref[1], href = ref[2], target = "_blank", rel = "noopener"))
}

.ref_card <- function(title, keys) {
  keys <- intersect(keys, names(REFS))
  if (length(keys) == 0) return(NULL)
  card(
    class = "mt-3",
    card_header(tags$b(title)),
    card_body(tags$ul(lapply(keys, .ref_li)))
  )
}

referencesUI_inline <- function() {
  div(
    h4("Key References & Recommended Reading"),
    card(
      card_header(tags$b("Foundational")),
      card_body(tags$ul(
        tags$li(tags$a("Borsboom (2017) — A network theory of mental disorders",
                        href = "https://doi.org/10.1177/1745691616672054", target = "_blank")),
        tags$li(tags$a("Fried et al. (2017) — Moving beyond depression",
                        href = "https://doi.org/10.1017/S0033291717002550", target = "_blank"))
      ))
    ),
    card(
      class = "mt-3",
      card_header(tags$b("Methodological")),
      card_body(tags$ul(
        tags$li(tags$a("Epskamp & Fried (2018) — Tutorial on regularized partial correlation networks",
                        href = "https://doi.org/10.1080/00273171.2018.1454823", target = "_blank")),
        tags$li(tags$a("Epskamp et al. (2018) — bootnet",
                        href = "https://doi.org/10.3758/s13428-017-0862-1", target = "_blank")),
        tags$li(tags$a("Robinaugh et al. (2016) — Expected Influence",
                        href = "https://doi.org/10.1017/S0033291715002974", target = "_blank")),
        tags$li(tags$a("Jones et al. (2019) — Bridge centrality",
                        href = "https://doi.org/10.1080/00273171.2019.1614898", target = "_blank")),
        tags$li(tags$a("Haslbeck & Fried (2017) — Node predictability",
                        href = "https://doi.org/10.1371/journal.pone.0172915", target = "_blank")),
        tags$li(tags$a("van Borkulo et al. (2022) — Network Comparison Test",
                        href = "https://doi.org/10.1177/25152459211081396", target = "_blank"))
      ))
    ),
    card(
      class = "mt-3",
      card_header(tags$b("Critical Perspectives")),
      card_body(tags$ul(
        tags$li(tags$a("Bringmann et al. (2019) — What do centrality measures measure?",
                        href = "https://doi.org/10.1177/0956797619867226", target = "_blank")),
        tags$li(tags$a("Forbes et al. (2017/2019) — Replicability of network structures",
                        href = "https://doi.org/10.1080/00273171.2019.1672515", target = "_blank")),
        tags$li(tags$a("Fried & Cramer (2017) — Moving forward",
                        href = "https://doi.org/10.1177/1745691617729050", target = "_blank")),
        tags$li(tags$a("Fisher et al. (2018) — Lack of group-to-individual generalizability",
                        href = "https://doi.org/10.1037/abn0000348", target = "_blank")),
        tags$li(tags$a("Williams et al. (2019) — Limitations of penalized likelihood approaches",
                        href = "https://doi.org/10.1080/00273171.2019.1575716", target = "_blank"))
      ))
    ),
    card(
      class = "mt-3",
      card_header(tags$b("Advanced")),
      card_body(tags$ul(
        tags$li(tags$a("Golino & Epskamp (2017) — Exploratory Graph Analysis",
                        href = "https://doi.org/10.1371/journal.pone.0174035", target = "_blank")),
        tags$li(tags$a("Christensen & Golino (2021) — Bootstrap EGA stability",
                        href = "https://doi.org/10.1037/met0000380", target = "_blank")),
        tags$li(tags$a("Williams et al. (2020) — BGGM",
                        href = "https://doi.org/10.1177/2515245920930289", target = "_blank")),
        tags$li(tags$a("Haslbeck & Waldorp (2020) — mgm",
                        href = "https://doi.org/10.3758/s13428-015-0594-5", target = "_blank")),
        tags$li(tags$a("Williams & Rast (2020) — Rethinking partial correlation networks",
                        href = "https://doi.org/10.1111/bmsp.12186", target = "_blank"))
      ))
    )
  )
}

# ── Theme ─────────────────────────────────────────────────────────────────────
app_theme <- bs_theme(
  version    = 5,
  bootswatch = "flatly",
  primary    = "#3498db",
  secondary  = "#95a5a6",
  success    = "#27ae60",
  danger     = "#c0392b",
  warning    = "#e67e22",
  info       = "#2980b9",
  base_font  = font_google("Inter"),
  `enable-rounded` = TRUE
)

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_navbar(
  id    = "main_nav",
  title = tags$span(
    tags$b("Cleome", class = "text-primary"),
    tags$span(" · a network analysis tool", class = "text-secondary")
  ),
  theme        = app_theme,
  window_title = "Cleome",
  lang         = "en",
  navbar_options = navbar_options(bg = "#2c3e50"),

  # Include custom CSS, JS, shinyjs, shinyFeedback
  header = tagList(
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(rel = "stylesheet", href = "custom.css"),
      tags$link(
        rel  = "stylesheet",
        href = "https://cdn.jsdelivr.net/npm/bootstrap-icons@1.11.3/font/bootstrap-icons.min.css"
      ),
      tags$script(src = "js/picker_shiftclick.js"),
      tags$script(src = "js/ui_helpers.js"),
      tags$script(src = "js/var_search.js"),
      tags$script(src = "js/switch_shiftclick.js"),
      tags$script(src = "js/app_ux.js")
    ),
    useShinyjs(),
    useShinyFeedback()
  ),

  # ── Step 1: Import ──────────────────────────────────────────────────────────
  nav_panel(
    title = tags$span(bsicons::bs_icon("upload"), " 1 Import"),
    value = "import",
    div(class = "container-fluid py-3", importUI("import"))
  ),

  # ── Step 2: Diagnostics ─────────────────────────────────────────────────────
  nav_panel(
    title = tags$span(bsicons::bs_icon("clipboard-data"), " 2 Diagnostics"),
    value = "diagnostics",
    div(class = "container-fluid py-3", diagnosticsUI("diag"))
  ),

  # ── Step 3: Estimation ──────────────────────────────────────────────────────
  nav_panel(
    title = tags$span(bsicons::bs_icon("diagram-3"), " 3 Estimate"),
    value = "estimation",
    div(class = "container-fluid py-3", estimationUI("est"))
  ),

  nav_panel(
    title = tags$span(bsicons::bs_icon("eye"), " 4 Visualise"),
    value = "visualize",
    div(class = "container-fluid py-3", visualizationUI("viz"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("shield-check"), " 5 Stability"),
    value = "stability",
    div(class = "container-fluid py-3", stabilityUI("stab"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("star"), " 6 Centrality"),
    value = "centrality",
    div(class = "container-fluid py-3", centralityUI("cen"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("grid"), " 7 Communities"),
    value = "communities",
    div(class = "container-fluid py-3", communitiesUI("comm"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("link"), " 8 Bridge"),
    value = "bridge",
    div(class = "container-fluid py-3", bridgeUI("bridge"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("bullseye"), " 9 Predict"),
    value = "predictability",
    div(class = "container-fluid py-3", predictabilityUI("pred"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("arrow-left-right"), " 10 Compare"),
    value = "comparison",
    div(class = "container-fluid py-3", comparisonUI("comp"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("file-earmark-pdf"), " 11 Report"),
    value = "report",
    div(class = "container-fluid py-3", reportingUI("rep"))
  ),

  nav_panel(
    title = tags$span(bsicons::bs_icon("book"), " Glossary"),
    value = "glossary",
    div(class = "container-fluid py-3", glossaryUI_inline())
  ),

  nav_panel(
    title = tags$span(bsicons::bs_icon("journal-bookmark"), " References"),
    value = "references",
    div(class = "container-fluid py-3", referencesUI_inline())
  ),

  nav_spacer(),
  nav_item(uiOutput("autosave_indicator")),
  nav_item(
    tags$span(
      id      = "dark_mode_btn",
      class   = "nav-link text-light px-2",
      title   = "Toggle dark mode",
      style   = "cursor:pointer;",
      onclick = "Shiny.setInputValue('toggle_dark_mode', Math.random());",
      bsicons::bs_icon("moon-stars-fill")
    )
  ),
  nav_item(
    tags$a(
      class  = "nav-link text-light",
      href   = "https://github.com",
      target = "_blank",
      bsicons::bs_icon("github"), " Source"
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Global shared reactive state ─────────────────────────────────────────
  rv <- reactiveValues(
    # Data
    data              = NULL,
    data_name         = NULL,
    data_processed    = NULL,
    var_manifest      = NULL,
    analysis_data     = NULL,
    missing_method    = "pairwise",
    mice_m            = 5,
    mice_imp_list     = NULL,
    mice_imp_obj      = NULL,
    mi_pool_mode      = "dataset1",
    mi_pooled_sd      = NULL,

    # Network
    network_object    = NULL,
    weight_matrix     = NULL,
    node_names        = NULL,
    network_method    = NULL,
    estimation_params = NULL,

    # Centrality
    centrality_df     = NULL,
    r2_values         = NULL,

    # Parallel
    n_cores           = .n_cores,

    # Bootstrap
    boot_accuracy     = NULL,
    boot_stability    = NULL,
    cs_coefficients   = NULL,
    boot_ci           = NULL,

    # Communities
    community_membership  = NULL,
    community_labels      = NULL,
    community_colors      = NULL,
    community_source      = NULL,
    communities_preset    = NULL,
    manual_communities    = list(),
    boot_ega              = NULL,
    ega_result            = NULL,

    # Bridge
    bridge_result     = NULL,
    goldbricker       = NULL,

    # Group definitions (from import module)
    group_defs        = list(),

    # Alerts
    shown_alerts      = list(),

    # UX state tracking (stale-result detection)
    estimation_id        = 0L,
    stability_est_id     = 0L,
    centrality_est_id    = 0L,
    communities_est_id   = 0L,
    bridge_est_id        = 0L,
    predictability_est_id = 0L,

    # Dark mode
    dark_mode = FALSE
  )

  # -- Auto-save (ISO 9241-110:2020 robustness; prevents data loss on crash) -----
  # Saves non-transient rv fields every 5 minutes if session has data.
  .autosave_path <- file.path(tempdir(), "cleome_autosave.rds")
  autosave_timer <- reactiveTimer(300000)
  observe({
    autosave_timer()
    if (is.null(rv$network_object) && is.null(rv$data)) return()
    snap <- reactiveValuesToList(rv)
    snap$shown_alerts <- NULL
    tryCatch(saveRDS(snap, .autosave_path), error = function(e) NULL)
    shinyjs::runjs("var ind = document.getElementById('pn-autosave-text'); if(ind){ ind.style.opacity='1'; setTimeout(function(){ ind.style.opacity='0'; }, 3000); }")
  })

  # On startup: offer session restore if a save exists
  session$onFlushed(function() {
    if (file.exists(.autosave_path)) {
      showModal(modalDialog(
        title = tags$span(bsicons::bs_icon("cloud-arrow-up"), " Restore Previous Session?"),
        tags$p("A saved session from your last visit was found."),
        tags$p(class = "text-muted small",
               "Restoring will reload your data and network. Click 'Start Fresh' to begin a new analysis."),
        footer = tagList(
          actionButton("restore_session", "Restore Session", class = "btn-primary"),
          tags$button(type = "button", class = "btn btn-secondary ms-2",
                      `data-bs-dismiss` = "modal", "Start Fresh"),
          tags$button(type = "button", class = "btn btn-sm btn-outline-danger ms-3",
                      onclick = sprintf("Shiny.setInputValue('delete_autosave', Math.random()); bootstrap.Modal.getInstance(document.getElementById('%s')).hide();",
                                        "shiny-modal"),
                      "Delete saved session")
        ),
        easyClose = FALSE
      ))
    }
  }, once = TRUE)

  observeEvent(input$restore_session, {
    removeModal()
    tryCatch({
      snap <- readRDS(.autosave_path)
      for (nm in names(snap)) {
        tryCatch(rv[[nm]] <- snap[[nm]], error = function(e) NULL)
      }
      showNotification("Session restored successfully.", type = "message", duration = 5)
    }, error = function(e) {
      showNotification("Could not restore session — starting fresh.", type = "warning", duration = 8)
    })
  }, ignoreInit = TRUE)

  observeEvent(input$delete_autosave, {
    tryCatch(file.remove(.autosave_path), error = function(e) NULL)
  }, ignoreInit = TRUE)

  output$autosave_indicator <- renderUI({
    tags$span(
      class = "pn-autosave-indicator",
      style = "opacity:0; transition: opacity 0.5s;",
      id    = "pn-autosave-text",
      bsicons::bs_icon("cloud-check"), " Saved"
    )
  })

  # -- Dark mode toggle ---------------------------------------------------------
  # Persists preference to localStorage via app_ux.js custom message handler.
  # Evidence: Shieh & Ko (2005) Ergonomics — dark mode reduces eye strain.
  observeEvent(input$toggle_dark_mode, {
    rv$dark_mode <- !isTRUE(rv$dark_mode)
    session$sendCustomMessage("pn_set_dark_mode", rv$dark_mode)
  }, ignoreInit = TRUE)

  # On session init: read stored preference from localStorage
  observeEvent(input$dark_mode_stored, {
    if (identical(input$dark_mode_stored, "1")) {
      rv$dark_mode <- TRUE
      session$sendCustomMessage("pn_set_dark_mode", TRUE)
    }
  }, ignoreInit = TRUE, once = TRUE)


  # ── Tab navigation (triggered by "Go there" buttons in modules) ──────────
  observeEvent(input$pn_navigate_to, {
    nav_select("main_nav", input$pn_navigate_to)
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  # ── Module servers ────────────────────────────────────────────────────────
  importServer(        "import",  rv)
  diagnosticsServer(   "diag",    rv)
  estimationServer(    "est",     rv)
  visualizationServer( "viz",     rv)
  centralityServer(    "cen",     rv)
  stabilityServer(     "stab",    rv)
  communitiesServer(   "comm",    rv)
  bridgeServer(        "bridge",  rv)
  predictabilityServer("pred",    rv)
  comparisonServer(    "comp",    rv)
  reportingServer(     "rep",     rv)
  decisionlogServer(   "decisionlog", rv)
}

shinyApp(ui = ui, server = server)

# End of file
