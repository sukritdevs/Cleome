# Centralised reference list — every methodological citation used in the app
# Format: list(display_text, doi_url)

REFS <- list(

  # --- Core network estimation ---
  epskamp_tutorial = c(
    "Epskamp & Fried (2018) — Network estimation tutorial",
    "https://doi.org/10.1080/00273171.2018.1454823"
  ),
  epskamp_bootnet = c(
    "Epskamp et al. (2018) — bootnet: Estimating and visualising network structures",
    "https://doi.org/10.3758/s13428-017-0862-1"
  ),
  epskamp_qgraph = c(
    "Epskamp et al. (2012) — qgraph: Network visualisations",
    "https://doi.org/10.18637/jss.v048.i04"
  ),
  friedman_glasso = c(
    "Friedman et al. (2008) — Sparse inverse covariance estimation with glasso",
    "https://doi.org/10.1093/biostatistics/kxm045"
  ),
  foygel_ebic = c(
    "Foygel & Drton (2010) — Extended Bayesian information criteria for Gaussian graphical models",
    "https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html"
  ),
  williams_limits = c(
    "Williams et al. (2019) — Limitations of penalised likelihood approaches",
    "https://doi.org/10.1080/00273171.2019.1575716"
  ),
  williams_rast = c(
    "Williams & Rast (2020) — Back to the basics: Rethinking partial correlation network methodology",
    "https://doi.org/10.1111/bmsp.12186"
  ),

  # --- Ising / binary / mixed ---
  van_borkulo_ising = c(
    "van Borkulo et al. (2014) — A new method for constructing networks from binary data",
    "https://doi.org/10.1371/journal.pone.0112375"
  ),
  haslbeck_mgm = c(
    "Haslbeck & Waldorp (2015/2020) — mgm: Estimating time-varying mixed graphical models",
    "https://doi.org/10.3758/s13428-015-0594-5"
  ),

  # --- Bayesian ---
  williams_bggm = c(
    "Williams et al. (2020) — BGGM: Bayesian Gaussian Graphical Models in R",
    "https://doi.org/10.1177/2515245920930289"
  ),

  # --- Centrality ---
  opsahl_centrality = c(
    "Opsahl et al. (2010) — Node centrality in weighted networks",
    "https://doi.org/10.1016/j.socnet.2010.03.006"
  ),
  robinaugh_ei = c(
    "Robinaugh et al. (2016) — Identifying highly influential nodes in network models of psychopathology",
    "https://doi.org/10.1017/S0033291715002974"
  ),
  bringmann_centrality = c(
    "Bringmann et al. (2019) — What do centrality measures measure in psychological networks?",
    "https://doi.org/10.1177/0956797619867226"
  ),

  # --- Stability ---
  borsboom_network = c(
    "Borsboom & Cramer (2013) — Network analysis: An integrative approach to the structure of psychopathology",
    "https://doi.org/10.1146/annurev-clinpsy-050212-185608"
  ),

  # --- Community detection ---
  pons_walktrap = c(
    "Pons & Latapy (2005) — Computing communities in large networks using random walks",
    "https://doi.org/10.1007/11569596_31"
  ),
  blondel_louvain = c(
    "Blondel et al. (2008) — Fast unfolding of communities in large networks",
    "https://doi.org/10.1088/1742-5468/2008/10/P10008"
  ),
  traag_leiden = c(
    "Traag et al. (2019) — From Louvain to Leiden: guaranteeing well-connected communities",
    "https://doi.org/10.1038/s41598-019-41695-z"
  ),
  golino_ega = c(
    "Golino & Epskamp (2017) — Exploratory graph analysis: A new approach for estimating the number of dimensions",
    "https://doi.org/10.1371/journal.pone.0174035"
  ),
  christensen_ega_stability = c(
    "Christensen & Golino (2021) — Estimating the stability of psychological dimensions via bootstrap EGA",
    "https://doi.org/10.1037/met0000380"
  ),
  christensen_goldbricker = c(
    "Christensen et al. (2019) — Unique variable analysis: A novel approach to detect redundant variables",
    "https://doi.org/10.1037/met0000215"
  ),

  # --- Bridge ---
  jones_bridge = c(
    "Jones, Ma & McNally (2021) — Bridge centrality: A network approach to understanding comorbidity",
    "https://doi.org/10.1080/00273171.2019.1614898"
  ),
  holm_correction = c(
    "Holm (1979) — A simple sequentially rejective multiple test procedure",
    NA
  ),

  # --- Predictability ---
  haslbeck_predictability = c(
    "Haslbeck & Fried (2017) — How predictable do we expect the world to be?",
    "https://doi.org/10.1371/journal.pone.0172915"
  ),

  # --- Network comparison ---
  van_borkulo_nct = c(
    "van Borkulo et al. (2022) — Comparing network structures on three aspects",
    "https://doi.org/10.1177/25152459211081396"
  ),

  # --- Replication / critical ---
  forbes_replication = c(
    "Forbes et al. (2017/2019) — Are all personality dimensions truly replicable?",
    "https://doi.org/10.1080/00273171.2019.1672515"
  ),
  fried_cramer = c(
    "Fried & Cramer (2017) — Moving forward: Challenges and directions for psychopathological network theory",
    "https://doi.org/10.1177/1745691617729050"
  ),
  borsboom_theory = c(
    "Borsboom (2017) — A network theory of mental disorders",
    "https://doi.org/10.1177/1745691616672054"
  ),
  borsboom_comorbidity = c(
    "Borsboom et al. (2019) — The causal architecture of psychopathological symptoms",
    "https://doi.org/10.1177/1745691617995264"
  ),
  fried_moving = c(
    "Fried et al. (2017) — Moving beyond depression: Using network analysis to investigate comorbidity",
    "https://doi.org/10.1017/S0033291717002550"
  ),

  # --- Idiographic / ergodicity ---
  fisher_idiographic = c(
    "Fisher et al. (2018) — Lack of group-to-individual generalizability",
    "https://doi.org/10.1073/pnas.1711978115"
  ),
  molenaar_ergodicity = c(
    "Molenaar (2004) — A manifesto on psychology as idiographic science",
    "https://doi.org/10.1177/1088868304267587"
  ),

  # --- Missing data ---
  van_buuren_mice = c(
    "van Buuren & Groothuis-Oudshoorn (2011) — mice: Multivariate imputation by chained equations in R",
    "https://doi.org/10.18637/jss.v045.i03"
  ),
  graham_missing = c(
    "Graham (2009) — Missing data analysis: Making it work in the real world",
    "https://doi.org/10.1146/annurev.psych.58.110405.085530"
  ),
  little_rubin = c(
    "Little & Rubin (2002) — Statistical Analysis with Missing Data (2nd ed.)",
    "https://doi.org/10.1002/9781119013563"
  ),
  schafer_graham = c(
    "Schafer & Graham (2002) — Missing data: Our view of the state of the art",
    "https://doi.org/10.1037/1082-989X.7.2.147"
  ),
  sterne_mice = c(
    "Sterne et al. (2009) — Multiple imputation for missing data in epidemiological and clinical research",
    "https://doi.org/10.1136/bmj.b2393"
  ),
  little_mcar = c(
    "Little (1988) — A test of missing completely at random for multivariate data with missing values",
    "https://doi.org/10.2307/2290157"
  ),
  doove_cart = c(
    "Doove et al. (2014) — Recursive partitioning for missing data imputation in the presence of interaction effects",
    "https://doi.org/10.1016/j.csda.2013.10.025"
  ),

  # --- Network comparison (additional) ---
  hamaker_clpm = c(
    "Hamaker et al. (2015) — A critique of the cross-lagged panel model",
    "https://doi.org/10.1037/a0038889"
  )
)
