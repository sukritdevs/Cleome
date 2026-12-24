#' @include helpers_info_panels.R
NULL

# Centralised reference list — every methodological citation used in the app
# Format: list(display_text, doi_url)

REFS <- list(

  # --- Cleome itself (CITATION.cff; a Zenodo DOI, so its record in inst/extdata/references.json
  # comes from CITATION.cff rather than Crossref) ---
  cleome_software = c(
    "Bhatnagar (2026) \u2014 Cleome: A network analysis tool (Version 1.0.1) [Computer software]",
    "https://doi.org/10.5281/zenodo.25456346"
  ),

  # --- Core network estimation ---
  # NOTE: every DOI in this list was verified against Crossref (title + author + year).
  # If you add or change an entry, re-check that the DOI resolves to the intended paper.
  epskamp_tutorial = c(
    "Epskamp & Fried (2018) — A tutorial on regularized partial correlation networks",
    "https://doi.org/10.1037/met0000167"
  ),
  epskamp_bootnet = c(
    "Epskamp et al. (2018) — Estimating psychological networks and their accuracy: A tutorial paper (bootnet)",
    "https://doi.org/10.3758/s13428-017-0862-1"
  ),
  anyan_2026 = c(
    "Anyan et al. (2026) — Applying latent variable and network psychometric approaches for construct validation: A case study using the Metacognitions Questionnaire-30",
    "https://doi.org/10.1016/j.metip.2026.100259"
  ),
  savalei_2018 = c(
    "Savalei (2018) \u2014 On the computation of the RMSEA and CFI from the mean-and-variance corrected test statistic with nonnormal data in SEM",
    "https://doi.org/10.1080/00273171.2018.1455142"
  ),
  savalei_2021 = c(
    "Savalei (2021) \u2014 Improving fit indices in structural equation modeling with categorical data",
    "https://doi.org/10.1080/00273171.2020.1717922"
  ),
  golino_ega = c(
    "Golino & Epskamp (2017) — Exploratory graph analysis: A new approach for estimating the number of dimensions in psychological research",
    "https://doi.org/10.1371/journal.pone.0174035"
  ),
  golino_ega_sim = c(
    "Golino et al. (2020) — Investigating the performance of exploratory graph analysis and traditional techniques to identify the number of latent factors",
    "https://doi.org/10.1037/met0000255"
  ),
  christensen_bootega = c(
    "Christensen & Golino (2021) — Estimating the stability of psychological dimensions via bootstrap exploratory graph analysis",
    "https://doi.org/10.3390/psych3030032"
  ),
  christensen_loadings = c(
    "Christensen & Golino (2021) — On the equivalency of factor and network loadings",
    "https://doi.org/10.3758/s13428-020-01500-6"
  ),
  christensen_validation = c(
    "Christensen, Golino & Silvia (2020) — A psychometric network perspective on the validity and validation of personality trait questionnaires",
    "https://doi.org/10.1002/per.2265"
  ),
  wu_estabrook = c(
    "Wu & Estabrook (2016) — Identification of confirmatory factor analysis models of different levels of invariance for ordered categorical outcomes",
    "https://doi.org/10.1007/s11336-016-9506-0"
  ),
  chen_2007 = c(
    "Chen (2007) — Sensitivity of goodness of fit indexes to lack of measurement invariance",
    "https://doi.org/10.1080/10705510701301834"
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
    "Williams et al. (2019) — On nonregularized estimation of psychological networks",
    "https://doi.org/10.1080/00273171.2019.1575716"
  ),
  williams_rast = c(
    "Williams & Rast (2020) — Back to the basics: Rethinking partial correlation network methodology",
    "https://doi.org/10.1111/bmsp.12173"
  ),

  # --- Ising / binary / mixed ---
  van_borkulo_ising = c(
    "van Borkulo et al. (2014) — A new method for constructing networks from binary data",
    "https://doi.org/10.1038/srep05918"
  ),
  haslbeck_mgm = c(
    "Haslbeck & Waldorp (2020) — mgm: Estimating time-varying mixed graphical models in high-dimensional data",
    "https://doi.org/10.18637/jss.v093.i08"
  ),

  # --- Bayesian ---
  williams_bggm = c(
    "Williams & Mulder (2020) — BGGM: Bayesian Gaussian Graphical Models in R",
    "https://doi.org/10.31234/osf.io/t2cn7"
  ),

  # --- Centrality ---
  opsahl_centrality = c(
    "Opsahl et al. (2010) — Node centrality in weighted networks",
    "https://doi.org/10.1016/j.socnet.2010.03.006"
  ),
  robinaugh_ei = c(
    "Robinaugh, Millner & McNally (2016) — Identifying highly influential nodes in the complicated grief network",
    "https://doi.org/10.1037/abn0000181"
  ),
  bringmann_centrality = c(
    "Bringmann et al. (2019) — What do centrality measures measure in psychological networks?",
    "https://doi.org/10.1037/abn0000446"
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
  rosvall_infomap = c(
    "Rosvall & Bergstrom (2008) — Maps of random walks on complex networks reveal community structure",
    "https://doi.org/10.1073/pnas.0706851105"
  ),
  christensen_ega_stability = c(
    "Christensen & Golino (2021) — Estimating the stability of psychological dimensions via bootstrap exploratory graph analysis",
    "https://doi.org/10.3390/psych3030032"
  ),
  christensen_goldbricker = c(
    "Christensen, Garrido & Golino (2023) — Unique variable analysis: A network psychometrics method to detect local dependence",
    "https://doi.org/10.1080/00273171.2023.2194606"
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
    "Haslbeck & Fried (2017) — How predictable are symptoms in psychopathological networks? A reanalysis of 18 published datasets",
    "https://doi.org/10.1017/S0033291717001258"
  ),

  # --- Network comparison ---
  efron_bootstrap = c(
    "Efron & Tibshirani (1993) — An Introduction to the Bootstrap",
    "https://doi.org/10.1201/9780429246593"
  ),
  van_borkulo_nct = c(
    "van Borkulo et al. (2023) — Comparing network structures on three aspects: A permutation test",
    "https://doi.org/10.1037/met0000476"
  ),

  # --- Power / sample-size analysis ---
  constantin_powerly = c(
    "Constantin, Schuurman, & Vermunt (2021) — A General Monte Carlo Method for Sample Size Analysis in the Context of Network Models",
    "https://doi.org/10.31234/osf.io/j5v7u"
  ),

  # --- Moderated networks ---
  mgm_moderated = c(
    "Haslbeck & Waldorp (2020) — mgm: Estimating time-varying mixed graphical models in high-dimensional data",
    "https://doi.org/10.18637/jss.v093.i08"
  ),

  # --- Relative importance networks ---
  groemping_relaimpo = c(
    "Groemping (2006) — Relative Importance for Linear Regression in R: The Package relaimpo",
    "https://doi.org/10.18637/jss.v017.i01"
  ),

  # --- Replication / critical ---
  forbes_replication = c(
    "Forbes et al. (2017) — Evidence that psychopathology symptom networks have limited replicability",
    "https://doi.org/10.1037/abn0000276"
  ),
  fried_cramer = c(
    "Fried & Cramer (2017) — Moving forward: Challenges and directions for psychopathological network theory and methodology",
    "https://doi.org/10.1177/1745691617705892"
  ),
  borsboom_theory = c(
    "Borsboom (2017) — A network theory of mental disorders",
    "https://doi.org/10.1002/wps.20375"
  ),
  borsboom_comorbidity = c(
    "Cramer et al. (2010) — Comorbidity: A network perspective",
    "https://doi.org/10.1017/S0140525X09991567"
  ),
  fried_moving = c(
    "Fried et al. (2017) — Mental disorders as networks of problems: A review of recent insights",
    "https://doi.org/10.1007/s00127-016-1319-z"
  ),

  # --- Idiographic / ergodicity ---
  fisher_idiographic = c(
    "Fisher et al. (2018) — Lack of group-to-individual generalizability",
    "https://doi.org/10.1073/pnas.1711978115"
  ),
  molenaar_ergodicity = c(
    "Molenaar (2004) — A manifesto on psychology as idiographic science: Bringing the person back into scientific psychology, this time forever",
    "https://doi.org/10.1207/s15366359mea0204_1"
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
  ),

  # --- Causal discovery / DAG (Step "DAG") ---
  spirtes_glymour_scheines = c(
    "Spirtes, Glymour & Scheines (2000) — Causation, Prediction, and Search (2nd ed.)",
    "https://mitpress.mit.edu/9780262194402/causation-prediction-and-search/"
  ),
  kalisch_buhlmann_pc = c(
    "Kalisch & Bühlmann (2007) — Estimating high-dimensional directed acyclic graphs with the PC-algorithm",
    "https://www.jmlr.org/papers/v8/kalisch07a.html"
  ),
  scutari_bnlearn = c(
    "Scutari (2010) — Learning Bayesian networks with the bnlearn R package",
    "https://doi.org/10.18637/jss.v035.i03"
  ),
  geiger_heckerman_bge = c(
    "Geiger & Heckerman (1994) — Learning Gaussian Networks",
    "https://arxiv.org/abs/1302.6808"
  ),
  ryan_causal_network = c(
    "Ryan, Bringmann & Schuurman (2022) — The challenge of generating causal hypotheses using network models",
    "https://doi.org/10.1080/10705511.2022.2056039"
  ),
  briganti_bayesian_networks_tutorial = c(
    "Briganti, Scutari & McNally (2023) — A tutorial on Bayesian networks for psychopathology researchers",
    "https://doi.org/10.1037/met0000479"
  ),
  bebbington_dag_psychosis = c(
    "Bebbington et al. (2018) — Links between psychotic and neurotic symptoms in the general population: DAGs applied to survey data",
    "https://doi.org/10.1017/S0033291718000879"
  ),
  scutari_nagarajan_threshold = c(
    "Scutari & Nagarajan (2013) — Identifying significant edges in graphical models of molecular networks",
    "https://doi.org/10.1016/j.artmed.2012.12.006"
  ),
  ganai_autism_psychosis_dag = c(
    "Ganai (2025) — Autistic traits, psychosis proneness, and empathy in preadolescents: A network analysis",
    "https://doi.org/10.1038/s41598-025-21992-6"
  ),

  # --- Potential blueprints: reporting-style exemplars ---
  # Papers explicitly identified (via this project's own manuscript-writing
  # provenance audit, results_section_blueprint.html) as "tier-1" empirical
  # exemplars whose specific reporting CONVENTIONS (how a result is phrased,
  # what's stated in one sentence vs. separated, base-rate framing, etc.) —
  # not just their methodology — are worth imitating when writing up this
  # app's output. Distinct from the purely methodological citations above.
  burger_reporting_standards = c(
    "Burger, Isvoranu, Lunansky, Haslbeck, Epskamp, Hoekstra, Fried, Borsboom, & Blanken (2023) — Reporting standards for psychological network analyses in cross-sectional data",
    "https://doi.org/10.1037/met0000471"
  ),
  cai_depression_anxiety_network = c(
    "Cai, Chen, Li et al. (2024) — A network model of depressive and anxiety symptoms: A statistical evaluation",
    "https://doi.org/10.1038/s41380-023-02369-5"
  ),
  briganti_network_overview = c(
    "Briganti et al. (2024) — Network analysis: An overview for mental health research",
    "https://doi.org/10.1002/mpr.2034"
  ),
  tao_nurses_network = c(
    "Tao et al. (2024) — Interconnected mental health symptoms: Network analysis of depression, anxiety, stress, and burnout among psychiatric nurses",
    "https://doi.org/10.3389/fpsyt.2024.1485726"
  ),
  shin_park_stress_network = c(
    "Shin & Park (2025) — Perceived stress shapes symptom and social network dynamics",
    "https://doi.org/10.1186/s12888-025-07146-y"
  ),
  li_adolescent_comorbidity_network = c(
    "Li et al. (2025) — Longitudinal network analysis of depression, anxiety, and PTSD comorbidities among adolescents in regional China",
    "https://doi.org/10.3389/fpubh.2025.1522877"
  ),
  ding_comorbid_treatment_comparison = c(
    "Ding et al. (2024) — Network comparison analysis of comorbid depression and anxiety disorder before and after treatment",
    "https://doi.org/10.1007/s12144-023-05308-3"
  ),
  beard_depression_anxiety_structure = c(
    "Beard, Millner, Forgeard, Fried et al. (2016) — Network analysis of depression and anxiety symptom relationships in a psychiatric sample",
    "https://doi.org/10.1017/S0033291716002300"
  ),

  # --- DAG-specific reporting exemplars (added alongside the general
  # symptom-network papers above — same "reporting CONVENTIONS worth
  # imitating" purpose, but specifically for how a DIRECTED network's
  # results get phrased: root/upstream node naming, arc-count reporting,
  # directional-probability framing). Cross-checked against
  # D:\1 Work\DAST-DAG Research Reports\Directed Network Blueprint.html,
  # which synthesizes these papers' phrasing patterns in depth — see that
  # document's companion, the "DAG Results Section" deep-dive, for the full
  # analysis these citations support. ganai_autism_psychosis_dag and
  # briganti_bayesian_networks_tutorial already exist above (the
  # methodological DAG block) and are deliberately not duplicated here.
  he_adolescent_depanx_network = c(
    "He, Yang, Liang, Zhang, Zhang, & Chi (2025) — Exploring the co-occurrence of depression and anxiety symptoms among Chinese vocational high school adolescents through a network approach",
    "https://doi.org/10.3389/fpsyg.2025.1572011"
  ),
  zhang_gender_pathways_dag = c(
    "Zhang, Xia, Fu, Li, Shi, & Yang (2025) — Gender differences in psychosocial pathways to depression and anxiety: Cross-sectional and Bayesian causal network study",
    "https://doi.org/10.2196/76913"
  ),
  jannini_metabolic_depression_dag = c(
    "Jannini, Mollaioli, Longo, Di Lorenzo, Niolu, Federici, & Di Lorenzo (2025) — Mood and metabolism: A Bayesian network analysis of depressive symptoms in major depressive disorder and metabolic syndrome",
    "https://doi.org/10.3390/jpm15110563"
  ),
  yu_aud_comorbid_network = c(
    "Yu et al. (2025) — Network characteristics of comorbid symptoms in alcohol use disorder",
    "https://doi.org/10.1080/07853890.2024.2446691"
  ),
  zhou_mdd_disability_qol_dag = c(
    "Zhou, Zhou, Feng, Feng, Xiao, Chen, Yang, & Wang (2023) — The associations between depressive symptoms, functional impairment, and quality of life in patients with major depression: Undirected and Bayesian network analyses",
    "https://doi.org/10.1017/S0033291722003385"
  ),
  mcnally_ocd_depression_bayesian = c(
    "McNally, Mair, Mugno, & Riemann (2017) — Co-morbid obsessive-compulsive disorder and depression: A Bayesian network approach",
    "https://doi.org/10.1017/S0033291716003287"
  ),

  # --- Added: interpretation, reporting, moderation and relative-importance sources ---
  burger_raw_centrality_note = c(
    "Burger et al. (2023) — Reporting standards for psychological network analyses in cross-sectional data",
    "https://doi.org/10.1037/met0000471"
  ),
  haslbeck_moderated = c(
    "Haslbeck, Borsboom & Waldorp (2021) — Moderated network models",
    "https://doi.org/10.1080/00273171.2019.1677207"
  ),
  haslbeck_group_moderation = c(
    "Haslbeck (2022) — Estimating group differences in network models using moderation analysis",
    "https://doi.org/10.3758/s13428-021-01637-y"
  ),
  haslbeck_pred_method = c(
    "Haslbeck & Waldorp (2018) — How well do network models predict observations? On the importance of predictability in network models",
    "https://doi.org/10.3758/s13428-017-0910-x"
  ),
  robinaugh_2014_relimp = c(
    "Robinaugh et al. (2014) — Network analysis of persistent complex bereavement disorder in conjugally bereaved adults",
    "https://doi.org/10.1037/abn0000002"
  ),
  tonidandel_relimp = c(
    "Tonidandel & LeBreton (2011) — Relative importance analysis: A useful supplement to regression analysis",
    "https://doi.org/10.1007/s10869-010-9204-3"
  ),
  budescu_dominance = c(
    "Budescu (1993) — Dominance analysis: A new approach to the problem of relative importance of predictors in multiple regression",
    "https://doi.org/10.1037/0033-2909.114.3.542"
  ),
  isvoranu_epskamp = c(
    "Isvoranu & Epskamp (2023) — Which estimation method to choose in network psychometrics? Deriving guidelines for applied researchers",
    "https://doi.org/10.1037/met0000439"
  ),
  hallquist_centrality = c(
    "Hallquist, Wright & Molenaar (2021) — Problems with centrality measures in psychopathology symptom networks",
    "https://doi.org/10.1080/00273171.2019.1640103"
  ),
  fried_2018_ptsd = c(
    "Fried et al. (2018) — Replicability and generalizability of PTSD networks: A cross-cultural multisite study",
    "https://doi.org/10.1177/2167702617745092"
  ),
  costantini_2015 = c(
    "Costantini et al. (2015) — State of the aRt personality research: A tutorial on network analysis of personality data in R",
    "https://doi.org/10.1016/j.jrp.2014.07.003"
  ),
  fruchterman_reingold = c(
    "Fruchterman & Reingold (1991) — Graph drawing by force-directed placement",
    "https://doi.org/10.1002/spe.4380211102"
  ),
  chen_chen_ebic = c(
    "Chen & Chen (2008) — Extended Bayesian information criteria for model selection with large model spaces",
    "https://doi.org/10.1093/biomet/asn034"
  ),
  bringmann_2013 = c(
    "Bringmann et al. (2013) \u2014 A network approach to psychopathology: New insights into clinical longitudinal data",
    "https://doi.org/10.1371/journal.pone.0060188"
  ),
  epskamp_panelgvar = c(
    "Epskamp (2020) — Psychometric network models from time-series and panel data",
    "https://doi.org/10.1007/s11336-020-09697-3"
  ),
  preacher_parsimony = c(
    "Preacher (2006) \u2014 Quantifying parsimony in structural equation modeling",
    "https://doi.org/10.1207/s15327906mbr4103_1"
  ),
  maccallum_1992 = c(
    "MacCallum, Roznowski & Necowitz (1992) \u2014 Model modifications in covariance structure analysis: The problem of capitalization on chance",
    "https://doi.org/10.1037/0033-2909.111.3.490"
  ),
  bentler_chou = c(
    "Bentler & Chou (1987) \u2014 Practical issues in structural modeling",
    "https://doi.org/10.1177/0049124187016001004"
  ),
  kan_2020 = c(
    "Kan et al. (2020) — How to compare psychometric factor and network models",
    "https://doi.org/10.3390/jintelligence8040035"
  ),
  epskamp_ggm_2018 = c(
    "Epskamp, Waldorp, Mottus & Borsboom (2018) — The Gaussian graphical model in cross-sectional and time-series data",
    "https://doi.org/10.1080/00273171.2018.1454823"
  ),
  fried_2016_dsm = c(
    "Fried et al. (2016) — What are 'good' depression symptoms? Comparing the centrality of DSM and non-DSM symptoms of depression in a network analysis",
    "https://doi.org/10.1016/j.jad.2015.09.005"
  ),
  jones_networktools = c(
    "Jones (2017) — networktools: Tools for identifying important nodes in networks",
    "https://doi.org/10.32614/CRAN.package.networktools"
  ),
  moffa_dag_psychosis = c(
    "Moffa et al. (2017) — Using directed acyclic graphs in epidemiological research in psychosis: An analysis of the role of bullying in psychosis",
    "https://doi.org/10.1093/schbul/sbx013"
  )
)
