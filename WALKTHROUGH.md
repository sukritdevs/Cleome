# Worked example: from raw data to a finished APA manuscript section

This walks through every step of Cleome end to end using one of the bundled example datasets, so you can see what a complete session looks like before trying it on your own data. No external files are needed — everything here uses what's already in `R/data/`.

If you haven't launched the app yet, see the README's "Quick start" section first.

## The dataset

We'll use the **"PHQ-9 + GAD-7 (Bridge Analysis Demo)"** example (`R/data/combined_example.rds`), because it's the one built specifically to make every downstream step produce something meaningful to look at:

- 500 simulated respondents, 16 items: `PHQ1`–`PHQ9` (depression symptoms) and `GAD1`–`GAD7` (anxiety symptoms), each scored 0–3.
- Two cross-scale correlations are deliberately built in (PHQ2 "feeling hopeless" ↔ GAD1 "feeling anxious"; PHQ4 "feeling tired" ↔ GAD5 "restless"), so the network has real bridge structure to find, not just two disconnected clusters.
- The dataset carries a pre-defined `Depression`/`Anxiety` group split (`generate_examples.R`'s `attr(combined, "communities")`), which Cleome reads automatically on load — you'll see this show up as soon as you import it.

This mirrors a realistic case: two related symptom scales administered together, where the interesting question is how they connect to each other, not just how each behaves on its own.

## Import

1. Open the **Import** tab (it's the default landing tab).
2. In the **Quick Start — Example Dataset** card, choose **"PHQ-9 + GAD-7 (Bridge Analysis Demo)"** from the dropdown and click **Load Example**.
3. You'll immediately see: 16 variables classified (all ordinal, since they're 0–3 Likert items), and two analysis groups already populated — **Depression** (the 9 PHQ items) and **Anxiety** (the 7 GAD items) — because the example file's built-in group metadata is read automatically on load. You don't need to assign these by hand for this walkthrough, but note where that assignment UI lives (the bulk variable-group checklist), since you will need it for your own data.
4. No missing data handling is needed here (the simulated data has none) — skip past the missing-data options.

## Check Data

Open the **Diagnostics** tab. You'll get a one-screen summary table across all 16 items: skewness, kurtosis, and normality test results (Shapiro-Wilk/KS/Anderson-Darling, depending on sample size and settings) for each. Given the simulated data's mild floor effects (scores clipped to 0–3), don't be surprised to see a few items flagged as non-normal — that's expected and is itself worth noting in a real manuscript's Methods section, not something to "fix" before proceeding.

Also check the redundancy panel (`networktools::goldbricker`) — with two related-but-distinct scales, this is a genuinely useful check for whether any two items are so highly correlated they're effectively measuring the same thing (a common concern reviewers raise about symptom networks).

## Estimate

Open the **Estimate** tab.

1. Leave the default method as **EBICglasso** (regularised Gaussian graphical model) — appropriate here since ordinal items with several response categories are typically treated as continuous-with-Gaussian-copula via the correlation method, not as a binary/Ising model.
2. Leave **Correlation type** on its default, **"Auto — recommended"** (`cor_auto`), which applies polychoric correlations for ordinal items and Pearson for genuinely continuous ones automatically rather than making you choose per-variable.
3. Click **Estimate Network**. On 500 rows × 16 nodes this should return in well under a second.
4. You now have `rv$network_object` populated — every downstream tab is unlocked.

## Visualise

Open **Visualise**. You should see all 16 nodes, with PHQ items and GAD items visibly clustering into two denser blobs, connected by a small number of thinner cross-scale edges — those are the two deliberately-built bridge connections showing up. Try:
- Switching the layout and confirming the two-cluster structure persists regardless of layout algorithm (a real structural signal, not a layout artefact).
- Toggling edge thresholding down and up to see how many of the cross-scale edges survive at different thresholds.

Drag a few nodes in the Interactive view, then switch **View mode** to *Publication preview* — the nodes stay where you dropped them (the layout switches to *Manual*). Every download (PNG, SVG, PDF, TIFF), the Report & Export figure bundle and the Word report draw from that same preview, so the saved file is the figure you styled. Pick the raster resolution once under **Figure export** in the top bar (300 / 600 / 1200 dpi); SVG and PDF are vector and need no resolution.

Every size, width and threshold slider has an *exact* box beside it that accepts any number, so you are not limited to the slider's range. The **Directed (DAG)** page uses the same controls plus an *Arrange nodes* view, so DAG figures can be laid out by hand the same way.

## Stability

Open **Stability** and run both the edge-weight bootstrap (nonparametric) and the centrality-stability bootstrap (case-dropping). At n = 500 with 16 nodes this is a good, fast example of what a "well-behaved" result looks like: reasonably tight bootstrapped CIs around the edge weights, and CS-coefficients comfortably above the commonly-cited 0.25/0.5 stability thresholds (Epskamp et al., 2018) — a nice contrast if you later try this same exercise on a smaller or noisier dataset and see those numbers degrade.

## Centrality

Open **Centrality**. Look at Strength and Expected Influence (1-step) in particular — with the built-in cross-scale correlations, expect at least one of PHQ2/PHQ4/GAD1/GAD5 to stand out somewhat, since those are the items carrying the deliberately-added cross-scale signal.

## Communities

Open **Communities**. Since the Depression/Anxiety group assignment was already loaded from the dataset's metadata on Import, you can go straight to the **manual/theory-driven** option and confirm the two-group split matches what you saw visually in Step 4 — this is the "confirmatory" use of community detection (checking a theory-driven grouping against the data) rather than the "exploratory" use (letting an algorithm like Louvain or Infomap discover groups with no prior assumption). Try running Louvain or Infomap as well and compare: do they recover the same Depression/Anxiety split, or do they merge/split it differently? Either answer is informative and worth reporting.

## Bridge

Open **Bridge**, using the Depression/Anxiety community assignment from the Communities page. This is the payoff step for this particular example dataset: Bridge Strength and Bridge Expected Influence should flag PHQ2, PHQ4, GAD1, and/or GAD5 as elevated relative to other items in their own community — these are exactly the items carrying the built-in cross-scale correlations, so recovering them here is a genuine (if small-scale) validation that the bridge-analysis pipeline is working as intended.

## Predictability

Open **Predictability** (node predictability, R² via `mgm`). Nodes with more/stronger incoming edges — likely including the bridge nodes identified on the Bridge page — should show higher predictability, since predictability is mechanically related to how much of a node's variance is explained by its neighbours in the network.

## Compare Groups (optional for this walkthrough)

This dataset doesn't have a natural two-group split for the Network Comparison Test (there's only one simulated sample) — skip this step for this particular walkthrough, but note it's where you'd go if you had, say, a clinical-vs-community sample and wanted to test whether the network structure itself differs between them.

## Report & Export

Open **Report**.

1. Review the auto-drafted Methods paragraph — it should already mention: EBICglasso with the correlation method you chose, the bootstrap settings from Stability, the centrality-scaling choice from Centrality, the community-detection method from the Communities page (and citation), and a bridge-analysis sentence from Step 8 (also cited) — all pulled from the Decision Log entries logged automatically as you worked through the earlier steps, not written fresh at this point.
2. If you want to see the configurable-importance-tiers feature, expand **"Customise importance tiers for the Word (.docx) export"** and try demoting or promoting one result type, then generate the doc and confirm it moved to the section you chose.
3. Click **Generate APA Report** (or the equivalent Word-export button) and download the `.docx`. Open it and check: A4 page geometry, the three-tier Results structure (Main Text / Supplementary / Other), and that every figure/table number matches what you saw when downloading figures standalone from earlier steps.
4. Also try the standalone figure bundle and the Decision Log's own export (with its compliance checklist against Burger et al., 2023) — both are separate downloads from the same tab.

## What you should end up with

A Word document whose Results section reports, in the main text: the estimated network's basic structure and edge count, bootstrapped edge-weight accuracy (summarised), CS-coefficients for centrality stability, the two-community Depression/Anxiety structure, and the bridge-centrality finding that a small number of specific items connect the two symptom clusters — with the full tables, plots, and community-detection comparison details available in the supplementary section, exactly mirroring what you built up interactively across Steps 1–9.

From here, the natural next exercise is repeating this same walkthrough with your own data, substituting your own items and (if relevant) your own theoretically-motivated community grouping in place of the Depression/Anxiety split used here.


> Tip: **Run standard analysis** (Home page) performs Estimate, Centrality, Communities, Bridge and Predictability in one click; the pages above then show the results.
