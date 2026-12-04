# Script to generate example datasets bundled with the app.
# Dev-only utility (not sourced at runtime) — run once from the package
# root with pkgload::load_all(".") active; outputs are saved as .rds files
# in inst/extdata/, where mod_import.R loads them via golem::app_sys().

set.seed(42)
n <- 500

# --- PHQ-9 (depression) synthetic data ---
# Based on correlation structure reported in Fried et al. (2016)
# Items: PHQ1-PHQ9
sigma_phq9 <- matrix(c(
  1.00, 0.55, 0.45, 0.40, 0.48, 0.42, 0.38, 0.35, 0.30,
  0.55, 1.00, 0.52, 0.38, 0.44, 0.40, 0.36, 0.33, 0.28,
  0.45, 0.52, 1.00, 0.42, 0.46, 0.38, 0.34, 0.31, 0.26,
  0.40, 0.38, 0.42, 1.00, 0.50, 0.44, 0.40, 0.37, 0.32,
  0.48, 0.44, 0.46, 0.50, 1.00, 0.48, 0.44, 0.41, 0.36,
  0.42, 0.40, 0.38, 0.44, 0.48, 1.00, 0.52, 0.49, 0.44,
  0.38, 0.36, 0.34, 0.40, 0.44, 0.52, 1.00, 0.55, 0.50,
  0.35, 0.33, 0.31, 0.37, 0.41, 0.49, 0.55, 1.00, 0.58,
  0.30, 0.28, 0.26, 0.32, 0.36, 0.44, 0.50, 0.58, 1.00
), nrow = 9, byrow = TRUE)

raw_phq9 <- MASS::mvrnorm(n, mu = rep(1.5, 9), Sigma = sigma_phq9)
phq9 <- as.data.frame(apply(raw_phq9, 2, function(x) {
  x <- round(x)
  x[x < 0] <- 0
  x[x > 3] <- 3
  x
}))
colnames(phq9) <- paste0("PHQ", 1:9)
item_labels_phq9 <- c(
  "PHQ1" = "Little interest or pleasure",
  "PHQ2" = "Feeling down or hopeless",
  "PHQ3" = "Trouble sleeping",
  "PHQ4" = "Feeling tired",
  "PHQ5" = "Poor appetite or overeating",
  "PHQ6" = "Feeling bad about yourself",
  "PHQ7" = "Trouble concentrating",
  "PHQ8" = "Moving or speaking slowly / restless",
  "PHQ9" = "Thoughts of self-harm"
)
attr(phq9, "item_labels") <- item_labels_phq9
attr(phq9, "scale_name")  <- "PHQ-9 (Depression)"
saveRDS(phq9, "inst/extdata/phq9_example.rds")

# --- GAD-7 (anxiety) synthetic data ---
set.seed(123)
sigma_gad7 <- matrix(c(
  1.00, 0.60, 0.52, 0.48, 0.44, 0.40, 0.36,
  0.60, 1.00, 0.58, 0.54, 0.50, 0.46, 0.42,
  0.52, 0.58, 1.00, 0.56, 0.52, 0.48, 0.44,
  0.48, 0.54, 0.56, 1.00, 0.60, 0.56, 0.52,
  0.44, 0.50, 0.52, 0.60, 1.00, 0.62, 0.58,
  0.40, 0.46, 0.48, 0.56, 0.62, 1.00, 0.64,
  0.36, 0.42, 0.44, 0.52, 0.58, 0.64, 1.00
), nrow = 7, byrow = TRUE)

raw_gad7 <- MASS::mvrnorm(n, mu = rep(1.2, 7), Sigma = sigma_gad7)
gad7 <- as.data.frame(apply(raw_gad7, 2, function(x) {
  x <- round(x)
  x[x < 0] <- 0
  x[x > 3] <- 3
  x
}))
colnames(gad7) <- paste0("GAD", 1:7)
item_labels_gad7 <- c(
  "GAD1" = "Feeling nervous or anxious",
  "GAD2" = "Not being able to stop worrying",
  "GAD3" = "Worrying too much about different things",
  "GAD4" = "Trouble relaxing",
  "GAD5" = "Being so restless it is hard to sit still",
  "GAD6" = "Becoming easily annoyed or irritable",
  "GAD7" = "Feeling afraid as if something awful might happen"
)
attr(gad7, "item_labels") <- item_labels_gad7
attr(gad7, "scale_name")  <- "GAD-7 (Anxiety)"
saveRDS(gad7, "inst/extdata/gad7_example.rds")

# --- Combined PHQ-9 + GAD-7 (for bridge analysis demo) ---
set.seed(999)
# Add modest cross-scale correlations for bridge analysis interest
combined <- cbind(phq9, gad7)
# Introduce correlation between PHQ2 (hopeless) and GAD1 (anxious) and GAD5 (restless)
combined$PHQ2 <- combined$PHQ2 + 0.3 * combined$GAD1 + rnorm(n, 0, 0.5)
combined$PHQ4 <- combined$PHQ4 + 0.25 * combined$GAD5 + rnorm(n, 0, 0.5)
combined <- as.data.frame(apply(combined, 2, function(x) {
  x <- round(x); x[x < 0] <- 0; x[x > 3] <- 3; x
}))
attr(combined, "scale_name") <- "PHQ-9 + GAD-7 (Bridge Analysis Demo)"
attr(combined, "communities") <- list(
  Depression = paste0("PHQ", 1:9),
  Anxiety    = paste0("GAD", 1:7)
)
saveRDS(combined, "inst/extdata/combined_example.rds")

# --- Synthetic data with KNOWN community structure (for teaching) ---
set.seed(777)
# Two communities of 6 items each; within-community r ~0.5, between-community r ~0.1
make_community <- function(n, p_within, r_within = 0.5, r_between = 0.08) {
  total <- p_within * 2
  S <- matrix(r_between, total, total)
  diag(S) <- 1
  S[1:p_within, 1:p_within] <- r_within
  S[(p_within+1):total, (p_within+1):total] <- r_within
  diag(S) <- 1
  raw <- MASS::mvrnorm(n, mu = rep(0, total), Sigma = S)
  df  <- as.data.frame(apply(raw, 2, function(x) {
    x <- round(x + 2); x[x < 0] <- 0; x[x > 4] <- 4; x
  }))
  colnames(df) <- c(paste0("C1_", 1:p_within), paste0("C2_", 1:p_within))
  df
}
synthetic <- make_community(n, p_within = 6)
attr(synthetic, "scale_name")   <- "Synthetic — Known Two-Community Structure"
attr(synthetic, "communities")  <- list(Community1 = paste0("C1_", 1:6), Community2 = paste0("C2_", 1:6))
saveRDS(synthetic, "inst/extdata/synthetic_example.rds")

message("Example datasets generated successfully.")

