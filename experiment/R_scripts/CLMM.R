library(emmeans)
library(tidyverse)
library(ordinal)

# ============================================================
# DATA LOADING — COMPREHENSION ACCURACY
# ============================================================

dataset_comp <- read.csv(
  "C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/comprehension_accuracy.csv",
  stringsAsFactors = FALSE
)

dataset_comp$condition  <- factor(dataset_comp$condition,
                                  levels = c(1, 2, 3),
                                  labels = c("C1", "C2", "C3"))
dataset_comp$version    <- factor(dataset_comp$version,
                                  levels = c("messy", "refactored"))
dataset_comp$snippet_id <- factor(dataset_comp$snippet_id)


# ============================================================
# AGGREGATED COMPREHENSION SCORE (0-2 per block)
# ============================================================

score_summary <- dataset_comp %>%
  group_by(participant_id, condition, snippet_id, version) %>%
  summarise(comprehension_score = sum(as.numeric(comprehension_accuracy)),
            .groups = "drop")

score_pivot <- score_summary %>%
  pivot_wider(names_from = version, values_from = comprehension_score) %>%
  mutate(
    messy       = as.numeric(messy),
    refactored  = as.numeric(refactored),
    improvement = refactored - messy
  )


# ============================================================
# CLMM — COMPREHENSION ACCURACY (IMPROVEMENT)
# Outcome:   improvement (ordinal, -2 to +2)
# Fixed:     condition + snippet_id
# Random:    ~1 | participant_id
# ============================================================

dataset_improvement <- score_pivot %>%
  select(participant_id, condition, snippet_id, improvement)

dataset_improvement$condition <- factor(
  dataset_improvement$condition,
  levels = c("C1", "C2", "C3")
)

dataset_improvement$improvement_ord <- factor(
  dataset_improvement$improvement,
  levels  = c(-2, -1, 0, 1, 2),
  ordered = TRUE
)

clmm_improvement <- clmm(
  improvement_ord ~ condition + snippet_id + (1 | participant_id),
  data = dataset_improvement
)

cat("\n=== CLMM — Comprehension Accuracy Improvement ===\n")
print(summary(clmm_improvement))


# ============================================================
# LIKELIHOOD-RATIO TEST — omnibus condition effect
# chi^2(2) = 9.18, p = .010
# ============================================================

clmm_null <- clmm(
  improvement_ord ~ snippet_id + (1 | participant_id),
  data = dataset_improvement
)

cat("\n=== LRT: Interaction Mode (condition) effect on comprehension improvement ===\n")
print(anova(clmm_null, clmm_improvement))


# ============================================================
# PAIRWISE COMPARISONS — COMPREHENSION IMPROVEMENT
# Bonferroni-corrected; log-odds scale; exponentiated to OR
# ============================================================

cat("\n=== Pairwise Comparisons — Comprehension Improvement ===\n")
cat("(Bonferroni-corrected for 3 tests)\n")

emm_comp <- emmeans(clmm_improvement,
                    pairwise ~ condition,
                    adjust = "bonferroni",
                    mode   = "linear.predictor")

cat("\n--- Condition marginal means (log-odds scale) ---\n")
print(summary(emm_comp$emmeans))

cat("\n--- Pairwise contrasts with odds ratios ---\n")
emm_comp_contrasts <- summary(emm_comp$contrasts)

or_comp <- emm_comp_contrasts
or_comp$odds_ratio  <- round(exp(or_comp$estimate), 3)
or_comp$OR_95_lower <- round(exp(or_comp$estimate - 1.96 * or_comp$SE), 3)
or_comp$OR_95_upper <- round(exp(or_comp$estimate + 1.96 * or_comp$SE), 3)

print(or_comp[, c("contrast", "estimate", "SE", "z.ratio", "p.value",
                  "odds_ratio", "OR_95_lower", "OR_95_upper")])


# ============================================================
# DATA LOADING — PERCEIVED READABILITY
# ============================================================

dataset_read <- read.csv(
  "C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/readability_rank.csv",
  stringsAsFactors = FALSE
)

dataset_read$participant_id <- as.factor(dataset_read$participant_id)
dataset_read$condition <- factor(dataset_read$condition,
                                 levels = c(1, 2, 3),
                                 labels = c("Standard Copilot",
                                            "Real-time GazeCopilot",
                                            "Pre-set GazeCopilot"))
dataset_read$snippet_id <- as.factor(dataset_read$snippet_id)

dataset_read$readability_rank_ord <- factor(dataset_read$readability_rank,
                                            levels  = c(1, 2, 3),
                                            ordered = TRUE)


# ============================================================
# CLMM — PERCEIVED READABILITY
# Outcome:   readability_rank (ordinal, 1 = most readable, 3 = least)
# Fixed:     condition + snippet_id
# Random:    ~1 | participant_id
# Note:      snippet_id as fixed (not random): only 3 levels, insufficient
#            for reliable random-variance estimation
# ============================================================

clmm_read_full <- clmm(
  readability_rank_ord ~ condition + snippet_id + (1 | participant_id),
  data      = dataset_read,
  link      = "logit",
  threshold = "flexible"
)

cat("\n=== CLMM — Perceived Readability ===\n")
print(summary(clmm_read_full))


# ============================================================
# LRT 1 — Condition effect on readability (controlling for snippet)
# chi^2(2) = 30.09, p < .001
# ============================================================

clmm_read_snippet_only <- clmm(
  readability_rank_ord ~ snippet_id + (1 | participant_id),
  data      = dataset_read,
  link      = "logit",
  threshold = "flexible"
)

cat("\n=== LRT: Interaction Mode (condition) effect on perceived readability ===\n")
print(anova(clmm_read_snippet_only, clmm_read_full))


# ============================================================
# LRT 2 — Snippet effect on readability (controlling for condition)
# chi^2(2) = 0.35, p = .839 — confirms no snippet confound
# ============================================================

clmm_read_condition_only <- clmm(
  readability_rank_ord ~ condition + (1 | participant_id),
  data      = dataset_read,
  link      = "logit",
  threshold = "flexible"
)

cat("\n=== LRT: Code Snippet effect on perceived readability ===\n")
cat("(Expected non-significant: ranking task controls for snippet by design)\n")
print(anova(clmm_read_condition_only, clmm_read_full))


# ============================================================
# PAIRWISE COMPARISONS — PERCEIVED READABILITY
# Bonferroni-corrected; log-odds scale; exponentiated to OR
# Note: negative estimate = more favourable (lower) rank number
# ============================================================

cat("\n=== Pairwise Comparisons — Perceived Readability ===\n")
cat("(Bonferroni-corrected for 3 tests)\n")
cat("NOTE: ranks coded 1 (most readable) to 3 (least readable).\n")
cat("Negative estimates indicate more favourable rankings.\n")

emm_read <- emmeans(clmm_read_full,
                    pairwise ~ condition,
                    adjust = "bonferroni",
                    mode   = "linear.predictor")

cat("\n--- Condition marginal means (log-odds scale) ---\n")
print(summary(emm_read$emmeans))

cat("\n--- Pairwise contrasts with odds ratios ---\n")
emm_read_contrasts <- summary(emm_read$contrasts)

or_read <- emm_read_contrasts
or_read$odds_ratio  <- round(exp(or_read$estimate), 3)
or_read$OR_95_lower <- round(exp(or_read$estimate - 1.96 * or_read$SE), 3)
or_read$OR_95_upper <- round(exp(or_read$estimate + 1.96 * or_read$SE), 3)

print(or_read[, c("contrast", "estimate", "SE", "z.ratio", "p.value",
                  "odds_ratio", "OR_95_lower", "OR_95_upper")])