# =============================================================================
# READABILITY RANKING ANALYSIS
# Addressing Reviewer Comment C9:
# "Authors must clarify if they utilized Mixed-Effects Models with
#  'Participant ID' and 'Code Snippet' modeled as random effects."
#
# DESIGN NOTE: Readability ranking is a BETWEEN-SNIPPET ranking task.
# Each participant ranks all three refactored snippets (one per condition)
# from most (1) to least (3) readable AT THE END of the experiment.
# This means:
#   - Each rank is a relative judgment across all three conditions simultaneously
#   - Each participant contributes exactly one rank per condition (ranks 1, 2, 3)
#   - Snippet identity IS the condition: snippet A was always refactored by
#     the condition assigned to it for that participant (counterbalanced)
#   - Therefore snippet difficulty and condition are CROSSED, not confounded:
#     each snippet appears in each condition position across participants
#
# CONSEQUENCE FOR MODELLING:
# Unlike comprehension accuracy/confidence (where snippet difficulty could
# in principle confound within-condition scores), the ranking task is
# inherently controlled for snippet difficulty by design: participants
# compare all three snippets simultaneously and produce relative ranks.
# Snippet difficulty affects all ranks equally within a participant.
#
# Nevertheless, to fully address the reviewer's request, we:
# (1) Retain the original Friedman test (appropriate for ordinal rankings)
# (2) Add a CLMM with crossed random effects for participant and snippet
# (3) Add an LMM sensitivity check (as a robustness check)
# (4) Show that results are consistent across all approaches
#
# SENSITIVITY ANALYSIS (Reviewer Comment M1):
# This script runs the full analysis THREE TIMES:
#   Run 1: readability_rank        (original literature-derived thresholds)
#   Run 2: readability_rank_-20    (worst-case reassignment: -20% threshold)
#   Run 3: readability_rank_+20    (worst-case reassignment: +20% threshold)
#
# For runs 2 and 3, participants whose Real-time GazeCopilot prompt would
# have changed under the ±20% threshold perturbation are assigned the worst
# possible readability rank of 3 (least readable) in the data file. This
# represents the most conservative possible sensitivity check.
# =============================================================================

library(dplyr)
library(ggplot2)
library(reshape2)
library(ggpubr)
library(rstatix)
library(lme4)
library(lmerTest)
library(emmeans)
library(ordinal)
library(effectsize)

# =============================================================================
# DATA LOADING
# =============================================================================

dataset_raw <- read.csv("C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/readability_rank.csv",
                        stringsAsFactors = FALSE, check.names = FALSE)  # preserves special characters (-, +) in column names

if (!"snippet_id" %in% colnames(dataset_raw)) {
  stop("Column 'snippet_id' not found. Please add it based on your counterbalancing table (Table 2).")
}

# Verify that all three rank columns exist
expected_cols <- c("readability_rank", "readability_rank_-20", "readability_rank_+20")
missing_cols  <- setdiff(expected_cols, colnames(dataset_raw))
if (length(missing_cols) > 0) {
  stop(paste("Missing expected rank columns:", paste(missing_cols, collapse = ", ")))
}

# =============================================================================
# ANALYSIS FUNCTION
# Runs the full analysis pipeline for a given rank column.
# The chosen rank column is extracted and renamed to 'readability_rank',
# and all other rank columns are dropped to avoid conflicts.
# =============================================================================

run_readability_analysis <- function(dataset_raw, rank_col) {
  
  cat("\n")
  cat("#############################################################\n")
  cat(sprintf("# ANALYSIS RUN: %s\n", rank_col))
  cat("#############################################################\n\n")
  
  # --- Prepare dataset for this run ---
  # Keep only the selected rank column, renamed to 'readability_rank'.
  # Drop all other rank columns to avoid any naming conflicts.
  # Use base R renaming to safely handle special characters (-, +) in names.
  rank_cols_all <- c("readability_rank", "readability_rank_-20", "readability_rank_+20")
  cols_to_drop  <- intersect(setdiff(rank_cols_all, rank_col), colnames(dataset_raw))
  
  dataset <- dataset_raw
  # Drop other rank columns using base R (avoids dplyr issues with special chars)
  dataset <- dataset[ , !(colnames(dataset) %in% cols_to_drop)]
  # Rename selected rank column to generic name using base R
  colnames(dataset)[colnames(dataset) == rank_col] <- "readability_rank"
  
  dataset <- dataset %>%
    mutate(
      participant_id = as.factor(participant_id),
      condition      = factor(condition, levels = c(1, 2, 3),
                              labels = c("Standard Copilot",
                                         "Real-time GazeCopilot",
                                         "Pre-set GazeCopilot")),
      snippet_id     = as.factor(snippet_id)
    )
  
  cat("=============================================================\n")
  cat("DATASET OVERVIEW\n")
  cat("=============================================================\n")
  cat("Rows:", nrow(dataset), "\n")
  cat("Unique participants:", n_distinct(dataset$participant_id), "\n")
  cat("Unique snippets:", n_distinct(dataset$snippet_id), "\n")
  cat("Unique ranks:", sort(unique(dataset$readability_rank)), "\n")
  cat("NOTE: readability_rank is 1 (most readable) to 3 (least readable) — ORDINAL.\n\n")
  
  cat("DESIGN NOTE: The ranking task is inherently snippet-controlled.\n")
  cat("Participants rank all three refactored snippets simultaneously,\n")
  cat("so snippet difficulty affects all three conditions equally within\n")
  cat("each participant. The counterbalanced assignment ensures each snippet\n")
  cat("appears in each condition position across participants.\n\n")
  
  if (rank_col != "readability_rank") {
    cat("SENSITIVITY NOTE: For this run, participants whose Real-time\n")
    cat("GazeCopilot prompt would have changed under the", rank_col, "threshold\n")
    cat("perturbation have been assigned readability rank = 3 (worst case).\n\n")
  }
  
  # =============================================================================
  # DESCRIPTIVE STATISTICS
  # =============================================================================
  
  cat("=============================================================\n")
  cat("DESCRIPTIVE STATISTICS\n")
  cat("=============================================================\n")
  
  dataset %>%
    group_by(condition) %>%
    summarise(
      M      = round(mean(readability_rank), 3),
      Median = median(readability_rank),
      SD     = round(sd(readability_rank), 3),
      .groups = "drop"
    ) %>%
    print()
  
  cat("\n--- Count of participants assigning each rank per condition ---\n")
  rank_counts <- dataset %>%
    group_by(condition, readability_rank) %>%
    summarise(count = n(), .groups = "drop")
  print(rank_counts)
  
  
  # =============================================================================
  # ORIGINAL ANALYSIS: FRIEDMAN TEST
  # Appropriate for within-subjects ordinal rankings.
  # =============================================================================
  
  cat("\n=============================================================\n")
  cat("ORIGINAL ANALYSIS: FRIEDMAN TEST\n")
  cat("=============================================================\n")
  
  friedman_test_result <- dataset %>%
    friedman_test(readability_rank ~ condition | participant_id)
  print(friedman_test_result)
  
  friedman_effsize_result <- dataset %>%
    friedman_effsize(readability_rank ~ condition | participant_id)
  cat("\n--- Kendall's W (effect size) ---\n")
  print(friedman_effsize_result)
  
  cat("\n--- Post-hoc Pairwise Wilcoxon Signed-Rank Tests (Bonferroni) ---\n")
  pairwise_result <- dataset %>%
    pairwise_wilcox_test(readability_rank ~ condition,
                         paired = TRUE,
                         p.adjust.method = "bonferroni")
  print(pairwise_result)
  
  cat("\n--- Pairwise Effect Sizes (rank-biserial correlation) ---\n")
  pairwise_effsize <- dataset %>%
    wilcox_effsize(readability_rank ~ condition, paired = TRUE)
  print(pairwise_effsize)
  
  
  # =============================================================================
  # CLMM: CUMULATIVE LINK MIXED MODEL
  # =============================================================================
  
  cat("\n=============================================================\n")
  cat("CLMM: CUMULATIVE LINK MIXED MODEL\n")
  cat("(Correct mixed-effects model for ordinal rankings)\n")
  cat("=============================================================\n")
  
  dataset$readability_rank_ord <- factor(dataset$readability_rank,
                                         levels = c(1, 2, 3),
                                         ordered = TRUE)
  
  dataset$condition <- relevel(dataset$condition, ref = "Standard Copilot")
  
  # --- Full model: condition as fixed effect ---
  clmm_rank_full <- clmm(
    readability_rank_ord ~ condition +
      (1 | participant_id) +
      (1 | snippet_id),
    data      = dataset,
    link      = "logit",
    threshold = "flexible"
  )
  
  cat("\n--- CLMM Full Model Summary ---\n")
  print(summary(clmm_rank_full))
  
  # --- Null model: no fixed effects (for LRT) ---
  clmm_rank_null <- clmm(
    readability_rank_ord ~ 1 +
      (1 | participant_id) +
      (1 | snippet_id),
    data      = dataset,
    link      = "logit",
    threshold = "flexible"
  )
  
  cat("\n=============================================================\n")
  cat("LRT: Is Condition a Significant Predictor of Readability Rank?\n")
  cat("=============================================================\n")
  lrt_rank_condition <- anova(clmm_rank_null, clmm_rank_full)
  print(lrt_rank_condition)
  
  if (lrt_rank_condition$`Pr(>Chisq)`[2] < 0.05) {
    cat("\n*** Condition is a significant predictor (p < 0.05).\n")
    cat("    Readability rankings differ significantly across conditions.\n")
  } else {
    cat("\np >= 0.05: Condition is NOT a significant predictor.\n")
  }
  
  # --- Sensitivity: without snippet random effect ---
  clmm_rank_no_snippet <- clmm(
    readability_rank_ord ~ condition +
      (1 | participant_id),
    data      = dataset,
    link      = "logit",
    threshold = "flexible"
  )
  
  cat("\n=============================================================\n")
  cat("LRT: Is Snippet Random Effect Significant?\n")
  cat("=============================================================\n")
  lrt_rank_snippet <- anova(clmm_rank_no_snippet, clmm_rank_full)
  print(lrt_rank_snippet)
  
  if (lrt_rank_snippet$`Pr(>Chisq)`[2] < 0.05) {
    cat("\n*** Snippet random effect IS significant (p < 0.05).\n")
    cat("    Snippet difficulty is a confound — must be controlled.\n")
  } else {
    cat("\np >= 0.05: Snippet random effect is NOT significant.\n")
    cat("    Snippet difficulty did not confound readability rankings.\n")
    cat("    This is expected given the within-participant ranking design.\n")
  }
  
  # --- Random effects variance ---
  cat("\n=============================================================\n")
  cat("RANDOM EFFECTS VARIANCE SUMMARY\n")
  cat("=============================================================\n")
  print(VarCorr(clmm_rank_full))
  cat("\nIf snippet_id variance ≈ 0: snippet difficulty is NOT a confound.\n")
  cat("This is expected: the ranking task controls for snippet difficulty\n")
  cat("by construction (participants compare all snippets simultaneously).\n")
  
  # --- CLMM Post-hoc pairwise comparisons ---
  cat("\n=============================================================\n")
  cat("CLMM POST-HOC: Pairwise Condition Comparisons\n")
  cat("(Bonferroni-corrected for 3 tests)\n")
  cat("=============================================================\n")
  
  emm_rank <- emmeans(clmm_rank_full,
                      pairwise ~ condition,
                      adjust = "bonferroni",
                      mode   = "linear.predictor")
  
  cat("\n--- Cell means (log-odds scale) ---\n")
  print(summary(emm_rank$emmeans))
  
  cat("\n--- Pairwise contrasts ---\n")
  print(summary(emm_rank$contrasts))
  
  cat("\nNOTE: Estimates are on the log-odds scale (proportional odds model).\n")
  cat("A positive estimate means the first condition has HIGHER log-odds\n")
  cat("of a lower rank number (i.e., rated MORE readable).\n")
  
  
  # =============================================================================
  # LMM SENSITIVITY CHECK
  # =============================================================================
  
  cat("\n=============================================================\n")
  cat("LMM SENSITIVITY CHECK\n")
  cat("(Treats rank as continuous — for sensitivity only, not primary)\n")
  cat("=============================================================\n")
  
  dataset$readability_rank_num <- as.numeric(as.character(dataset$readability_rank_ord))
  
  lmm_rank_full <- lmer(readability_rank_num ~ condition +
                          (1 | participant_id) +
                          (1 | snippet_id),
                        data = dataset)
  
  cat("\n--- LMM WITH Snippet Random Effect ---\n")
  anova_lmm_full <- anova(lmm_rank_full)
  print(anova_lmm_full)
  
  emmeans_lmm <- emmeans(lmm_rank_full, pairwise ~ condition, adjust = "bonferroni")
  cat("\n--- LMM Post-hoc Pairwise Comparisons (Bonferroni) ---\n")
  print(summary(emmeans_lmm$contrasts))
  
  lmm_rank_no_snippet <- lmer(readability_rank_num ~ condition +
                                (1 | participant_id),
                              data = dataset)
  
  anova_lmm_no_snippet <- anova(lmm_rank_no_snippet)
  
  cat("\n--- LMM WITHOUT Snippet Random Effect ---\n")
  print(anova_lmm_no_snippet)
  
  cat("\n--- LRT: Snippet Random Effect in LMM ---\n")
  lrt_lmm_snippet <- anova(lmm_rank_no_snippet, lmm_rank_full)
  print(lrt_lmm_snippet)
  
  
  # =============================================================================
  # CONSISTENCY SUMMARY
  # =============================================================================
  
  cat("\n=============================================================\n")
  cat("CONSISTENCY SUMMARY ACROSS ALL METHODS\n")
  cat("=============================================================\n")
  cat(sprintf("%-35s %-20s %-20s %-20s\n",
              "Effect", "Friedman", "CLMM (LRT)", "LMM"))
  cat(strrep("-", 95), "\n")
  cat("Fill in from output above.\n\n")
  
  cat("KEY MESSAGES FOR REVIEWER C9:\n")
  cat("1. The Friedman test is the primary and most appropriate test for\n")
  cat("   within-subjects ordinal rankings. It is non-parametric and makes\n")
  cat("   no distributional assumptions.\n\n")
  cat("2. The CLMM with crossed random intercepts for participant and snippet\n")
  cat("   directly addresses the reviewer's request for a mixed-effects model.\n")
  cat("   It treats the outcome correctly as ordered categorical data.\n\n")
  cat("3. The ranking task is inherently controlled for snippet difficulty:\n")
  cat("   participants compare all three snippets simultaneously, so any\n")
  cat("   snippet-level difficulty affects all conditions equally within\n")
  cat("   each participant. The LRT for snippet random effect should confirm\n")
  cat("   this (expected: non-significant, variance ≈ 0).\n\n")
  cat("4. If Friedman, CLMM, and LMM all agree on significance pattern,\n")
  cat("   findings are triply validated and the reviewer concern is fully\n")
  cat("   addressed.\n")
  
  cat(sprintf("\n[END OF ANALYSIS RUN: %s]\n", rank_col))
  cat("#############################################################\n\n")
}


# =============================================================================
# RUN ANALYSIS THREE TIMES
# =============================================================================

# Run 1: Original readability ranks (literature-derived thresholds)
run_readability_analysis(dataset_raw, rank_col = "readability_rank")

# Run 2: Worst-case sensitivity check (-20% threshold perturbation)
# Affected participants have been assigned rank = 3 in the data file
run_readability_analysis(dataset_raw, rank_col = "readability_rank_-20")

# Run 3: Worst-case sensitivity check (+20% threshold perturbation)
# Affected participants have been assigned rank = 3 in the data file
run_readability_analysis(dataset_raw, rank_col = "readability_rank_+20")