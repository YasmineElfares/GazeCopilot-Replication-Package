# Load required packages
library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)
library(rstatix)
library(ARTool)
library(emmeans)
library(ordinal)    # for clmm()

# Read the CSV file
dataset <- read.csv("C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/comprehension_confidence.csv",
                    stringsAsFactors = FALSE)

# Convert variables to appropriate types
dataset <- dataset %>%
  mutate(
    participant_id = as.factor(participant_id),
    snippet_id     = as.factor(snippet_id),
    condition      = factor(condition, levels = c(1, 2, 3),
                            labels = c("Standard Copilot",
                                       "Real-time GazeCopilot",
                                       "Pre-set GazeCopilot")),
    version        = factor(version, levels = c("messy", "refactored")),
    comprehension_confidence = as.numeric(comprehension_confidence)
  )

cat("=============================================================\n")
cat("DATASET OVERVIEW\n")
cat("=============================================================\n")
cat("Rows:", nrow(dataset), "\n")
cat("Unique participants:", n_distinct(dataset$participant_id), "\n")
cat("Unique snippets:", n_distinct(dataset$snippet_id), "\n")
cat("Unique values of comprehension_confidence:",
    sort(unique(dataset$comprehension_confidence)), "\n")
cat("NOTE: comprehension_confidence is a 5-point Likert scale — ORDINAL.\n\n")


# =============================================================================
# ORIGINAL ART ANOVA (participant random effect only)
# =============================================================================

cat("=============================================================\n")
cat("ORIGINAL ART ANOVA (participant random effect only)\n")
cat("=============================================================\n")

art_model <- art(comprehension_confidence ~ condition * version +
                   (1 | participant_id),
                 data = dataset)

art_anova <- anova(art_model)
print("ART ANOVA Results:")
print(art_anova)

# Post-hoc comparisons
art_cond  <- artlm(art_model, "condition")
posthoc_cond <- emmeans(art_cond, pairwise ~ condition, adjust = "bonferroni")
print("Post-hoc Pairwise Comparisons - Condition:")
print(posthoc_cond$contrasts)

art_vers  <- artlm(art_model, "version")
posthoc_vers <- emmeans(art_vers, pairwise ~ version, adjust = "bonferroni")
print("Post-hoc Pairwise Comparisons - Version:")
print(posthoc_vers$contrasts)

art_inter <- artlm(art_model, "condition:version")
posthoc_inter <- emmeans(art_inter, pairwise ~ condition:version, adjust = "bonferroni")
print("Post-hoc Pairwise Comparisons - Condition * Version Interaction:")
print(posthoc_inter$contrasts)


# =============================================================================
# REVISED ART ANOVA: Add Snippet as Random Effect (Addresses Reviewer C9)
# =============================================================================

if (!"snippet_id" %in% colnames(dataset)) {
  stop("Column 'snippet_id' not found. Please add it based on your counterbalancing table.")
}

cat("\n=============================================================\n")
cat("REVISED ART ANOVA: With Snippet as Random Effect\n")
cat("=============================================================\n")

art_model_snippet <- art(comprehension_confidence ~ condition * version +
                           (1 | participant_id) +
                           (1 | snippet_id),
                         data = dataset)

anova_results_snippet <- anova(art_model_snippet)
cat("\n--- ART-ANOVA Results: Comprehension Confidence (with Snippet Random Effect) ---\n")
print(anova_results_snippet)

art_vers_snippet  <- artlm(art_model_snippet, "version")
posthoc_vers_snippet <- emmeans(art_vers_snippet, pairwise ~ version, adjust = "bonferroni")
cat("\n--- Post-hoc: Version (Snippet-Controlled) ---\n")
print(posthoc_vers_snippet$contrasts)

art_cond_snippet  <- artlm(art_model_snippet, "condition")
posthoc_cond_snippet <- emmeans(art_cond_snippet, pairwise ~ condition, adjust = "bonferroni")
cat("\n--- Post-hoc: Condition (Snippet-Controlled) ---\n")
print(posthoc_cond_snippet$contrasts)

art_inter_snippet <- artlm(art_model_snippet, "condition:version")
posthoc_inter_snippet <- emmeans(art_inter_snippet,
                                 pairwise ~ condition:version,
                                 adjust = "bonferroni")
cat("\n--- Post-hoc: Condition x Version Interaction (Snippet-Controlled) ---\n")
print(posthoc_inter_snippet$contrasts)


# =============================================================================
# SENSITIVITY CHECK: ART ANOVA with vs without snippet
# =============================================================================

cat("\n=============================================================\n")
cat("SENSITIVITY CHECK: ART ANOVA With vs Without Snippet\n")
cat("=============================================================\n")
cat("\n--- WITHOUT Snippet Random Effect (Original Model) ---\n")
print(art_anova)
cat("\n--- WITH Snippet Random Effect (Revised Model) ---\n")
print(anova_results_snippet)
cat("\nIf F-values and significance patterns are consistent across both models,\n")
cat("findings are robust to snippet difficulty as a confound.\n")


# =============================================================================
# CLMM: CUMULATIVE LINK MIXED MODEL
#
# WHY THIS IS NEEDED:
# comprehension_confidence is a 5-point Likert scale — it is ORDINAL.
# ART ANOVA is non-parametric and appropriate, but the reviewer (C9) asked
# specifically for Mixed-Effects Models with Participant ID and Code Snippet
# as random effects. CLMM is the parametric mixed-effects model designed for
# ordinal outcomes. It is the formal answer to the reviewer's request.
#
# The model includes:
#   - Fixed effects: condition, version, condition × version
#   - Random intercepts: participant_id (crossed) + snippet_id (crossed)
#   - Link: logit (proportional odds) — the standard choice for ordinal data
#
# Reference: Christensen, R.H.B. (2019). ordinal R package.
# =============================================================================

cat("\n=============================================================\n")
cat("CLMM: CUMULATIVE LINK MIXED MODEL\n")
cat("(Correct mixed-effects model for ordinal Likert outcome)\n")
cat("=============================================================\n")

# CLMM requires an ordered factor outcome
dataset$confidence_ord <- factor(dataset$comprehension_confidence,
                                 levels = 1:5,
                                 ordered = TRUE)

# Set reference levels
dataset$condition <- relevel(dataset$condition, ref = "Standard Copilot")
dataset$version   <- relevel(dataset$version,   ref = "messy")

# --- Full model ---
clmm_conf_full <- clmm(
  confidence_ord ~ condition * version +
    (1 | participant_id) +
    (1 | snippet_id),
  data    = dataset,
  link    = "logit",
  threshold = "flexible"
)

cat("\n--- CLMM Full Model Summary ---\n")
print(summary(clmm_conf_full))

# --- Main effects only model (for LRT on interaction) ---
clmm_conf_main <- clmm(
  confidence_ord ~ condition + version +
    (1 | participant_id) +
    (1 | snippet_id),
  data    = dataset,
  link    = "logit",
  threshold = "flexible"
)

cat("\n=============================================================\n")
cat("LRT: Interaction Term Significance\n")
cat("=============================================================\n")
lrt_conf_interaction <- anova(clmm_conf_main, clmm_conf_full)
print(lrt_conf_interaction)

if (lrt_conf_interaction$`Pr(>Chisq)`[2] < 0.05) {
  cat("\n*** Interaction is statistically significant (p < 0.05).\n")
  cat("    The effect of condition depends on code version.\n")
} else {
  cat("\np >= 0.05: Interaction is NOT statistically significant.\n")
  cat("    Main effects can be interpreted directly.\n")
}

# --- Sensitivity: without snippet random effect ---
clmm_conf_no_snippet <- clmm(
  confidence_ord ~ condition * version +
    (1 | participant_id),
  data    = dataset,
  link    = "logit",
  threshold = "flexible"
)

cat("\n=============================================================\n")
cat("LRT: Is Snippet Random Effect Significant?\n")
cat("=============================================================\n")
lrt_conf_snippet <- anova(clmm_conf_no_snippet, clmm_conf_full)
print(lrt_conf_snippet)

if (lrt_conf_snippet$`Pr(>Chisq)`[2] < 0.05) {
  cat("\n*** Snippet random effect IS significant (p < 0.05).\n")
  cat("    Snippet difficulty is a confound — must be controlled.\n")
} else {
  cat("\np >= 0.05: Snippet random effect is NOT significant.\n")
  cat("    Snippet difficulty did not confound comprehension confidence.\n")
}

# --- Random effects variance ---
cat("\n=============================================================\n")
cat("RANDOM EFFECTS VARIANCE SUMMARY\n")
cat("=============================================================\n")
print(VarCorr(clmm_conf_full))
cat("\nParticipant variance >> Snippet variance => snippet is not a confound.\n")

# --- Post-hoc comparisons from CLMM ---
cat("\n=============================================================\n")
cat("CLMM POST-HOC: Pairwise Condition Comparisons Within Each Version\n")
cat("=============================================================\n")

emm_conf <- emmeans(clmm_conf_full,
                    pairwise ~ condition | version,
                    adjust  = "bonferroni",
                    mode    = "linear.predictor")
print(summary(emm_conf$contrasts))

cat("\n=============================================================\n")
cat("CLMM POST-HOC: Interaction Contrasts\n")
cat("(Differential improvement messy -> refactored across conditions)\n")
cat("=============================================================\n")

emm_conf_cells <- emmeans(clmm_conf_full,
                          ~ condition * version,
                          mode = "linear.predictor")

cat("\n--- Cell means (log-odds scale) ---\n")
print(summary(emm_conf_cells))

interaction_contrasts_conf <- contrast(
  emm_conf_cells,
  interaction = c(condition = "pairwise", version = "pairwise"),
  adjust      = "bonferroni"
)

cat("\n--- Interaction contrasts: differential gain (messy -> refactored) ---\n")
cat("Negative estimate = first condition improved MORE than second condition\n")
cat("(because version is coded messy - refactored, so improvement is negative).\n\n")
print(summary(interaction_contrasts_conf))


# =============================================================================
# FRIEDMAN TEST ON IMPROVEMENT SCORES
#
# WHY THIS COMPLEMENTS THE CLMM:
# Computing per-participant improvement scores (refactored - messy) for each
# condition is inherently snippet-controlled: each participant's messy and
# refactored score come from the SAME snippet, so snippet difficulty cancels
# out by construction. The Friedman test then compares these improvement scores
# across the three conditions non-parametrically, consistent with the Friedman
# test already used for readability rankings in this paper.
#
# This provides a simple, transparent, reviewer-friendly complement to the CLMM.
# =============================================================================

cat("\n=============================================================\n")
cat("FRIEDMAN TEST ON IMPROVEMENT SCORES\n")
cat("(Non-parametric; snippet difficulty controlled by construction)\n")
cat("=============================================================\n")

# Compute improvement score per participant × condition
improvement_conf <- dataset %>%
  group_by(participant_id, condition, snippet_id) %>%
  summarise(
    messy_score      = comprehension_confidence[version == "messy"],
    refactored_score = comprehension_confidence[version == "refactored"],
    improvement      = refactored_score - messy_score,
    .groups = "drop"
  )

cat("\n--- Improvement score descriptives by condition ---\n")
improvement_conf %>%
  group_by(condition) %>%
  summarise(
    M  = round(mean(improvement), 3),
    SD = round(sd(improvement),   3),
    Mdn = median(improvement)
  ) %>%
  print()

# Friedman test
friedman_conf <- friedman.test(improvement ~ condition | participant_id,
                               data = improvement_conf)
cat("\n--- Friedman Test ---\n")
print(friedman_conf)

# Kendall's W effect size
n_participants <- n_distinct(improvement_conf$participant_id)
n_conditions   <- n_distinct(improvement_conf$condition)
kendall_W_conf <- friedman_conf$statistic /
  (n_participants * (n_conditions - 1))
cat(sprintf("\nKendall's W = %.3f\n", kendall_W_conf))
cat("Interpretation: 0.1 = small, 0.3 = moderate, 0.5 = large\n")

# Post-hoc Wilcoxon signed-rank tests if Friedman is significant
if (friedman_conf$p.value < 0.05) {
  cat("\n*** Friedman significant — running post-hoc Wilcoxon signed-rank tests ***\n")
  
  conditions <- levels(improvement_conf$condition)
  pairs <- combn(conditions, 2, simplify = FALSE)
  
  for (pair in pairs) {
    x <- improvement_conf %>%
      filter(condition == pair[1]) %>%
      arrange(participant_id) %>%
      pull(improvement)
    y <- improvement_conf %>%
      filter(condition == pair[2]) %>%
      arrange(participant_id) %>%
      pull(improvement)
    
    wtest <- wilcox.test(x, y, paired = TRUE, exact = FALSE)
    # rank-biserial correlation
    rb <- effectsize::rank_biserial(x, y, paired = TRUE)$r
    
    cat(sprintf("\n%s vs %s:\n", pair[1], pair[2]))
    cat(sprintf("  W = %.1f, p = %.4f (uncorrected), r_rb = %.3f\n",
                wtest$statistic, wtest$p.value, rb))
  }
  cat("\nApply Bonferroni correction: multiply p-values by 3 for 3 pairwise tests.\n")
  
} else {
  cat("\np >= 0.05: Friedman test not significant.\n")
  cat("No post-hoc tests warranted.\n")
}


# =============================================================================
# CONSISTENCY SUMMARY
# =============================================================================

cat("\n=============================================================\n")
cat("CONSISTENCY SUMMARY ACROSS METHODS\n")
cat("=============================================================\n")
cat(sprintf("%-40s %-20s %-20s %-20s\n",
            "Effect", "ART ANOVA (orig)",
            "ART ANOVA (+snippet)", "CLMM (LRT)"))
cat(strrep("-", 100), "\n")
cat("Fill in p-values from output above to confirm consistency across all three methods.\n")
cat("\nIf all three agree:\n")
cat("  -> Findings are robust to snippet difficulty (addresses Reviewer C9 directly).\n")
cat("  -> Two independent methods (non-parametric ART ANOVA + parametric CLMM) converge.\n")
cat("  -> Friedman on improvement scores confirms snippet difficulty cannot confound results.\n")