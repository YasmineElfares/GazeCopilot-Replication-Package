# ==============================
# 1. Load libraries
# ==============================
library(dplyr)
library(irr)

# ==============================
# 2. Load data
# ==============================
dataset <- read.csv("C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/user_prompt_evaluation.csv",
                    stringsAsFactors = FALSE)

# ==============================
# 3. Remove prompt-text row
# ==============================
dataset_clean <- dataset[-1, ]

# ==============================
# 4. Likert mapping
# ==============================
likert_map <- c(
  "Strongly Disagree" = 1,
  "Disagree"          = 2,
  "Neutral"           = 3,
  "Agree"             = 4,
  "Strongly Agree"    = 5
)

# ==============================
# 5. Convert to numeric
# ==============================
dataset_numeric <- dataset_clean %>%
  mutate(across(everything(), ~ as.numeric(likert_map[trimws(.)])))

# ==============================
# 6. Transpose (prompts = rows)
# ==============================
ratings_matrix <- t(dataset_numeric)
ratings_matrix <- as.data.frame(ratings_matrix)

# Rename columns (2 raters)
colnames(ratings_matrix) <- c("rater1", "rater2")

# ==============================
# 7. Basic checks
# ==============================
cat("Number of prompts:", nrow(ratings_matrix), "\n")
cat("Number of raters:", ncol(ratings_matrix), "\n")

# ==============================
# 8. Descriptive statistics
# ==============================

# Per-rater stats
desc_stats <- data.frame(
  rater = c("Rater 1", "Rater 2"),
  mean  = c(mean(ratings_matrix$rater1), mean(ratings_matrix$rater2)),
  median= c(median(ratings_matrix$rater1), median(ratings_matrix$rater2)),
  sd    = c(sd(ratings_matrix$rater1), sd(ratings_matrix$rater2))
)

print(desc_stats)

# Overall stats
overall_mean   <- mean(unlist(ratings_matrix))
overall_median <- median(unlist(ratings_matrix))
overall_sd     <- sd(unlist(ratings_matrix))

cat("\nOverall Mean:", overall_mean, "\n")
cat("Overall Median:", overall_median, "\n")
cat("Overall SD:", overall_sd, "\n")

# ==============================
# 9. Inter-rater reliability
# ==============================

# Cohen's Kappa
kappa_unweighted <- kappa2(ratings_matrix, weight = "unweighted")
kappa_linear     <- kappa2(ratings_matrix, weight = "equal")
kappa_quadratic  <- kappa2(ratings_matrix, weight = "squared")

cat("\n=== Cohen's Kappa ===\n")
print(kappa_unweighted)
print(kappa_linear)
print(kappa_quadratic)

# ICC (2-way, absolute agreement)
icc_result <- icc(ratings_matrix,
                  model = "twoway",
                  type  = "agreement",
                  unit  = "single")

cat("\n=== ICC (2,1) ===\n")
print(icc_result)

# ==============================
# 10. Agreement metrics
# ==============================

exact_agree    <- mean(ratings_matrix$rater1 == ratings_matrix$rater2)
adjacent_agree <- mean(abs(ratings_matrix$rater1 - ratings_matrix$rater2) <= 1)

cat("\n=== Agreement ===\n")
cat(sprintf("Exact agreement: %.1f%%\n", 100 * exact_agree))
cat(sprintf("Adjacent agreement (±1): %.1f%%\n", 100 * adjacent_agree))

# ==============================
# 11. Disagreement analysis
# ==============================

disagreement_df <- ratings_matrix %>%
  mutate(
    difference = abs(rater1 - rater2),
    agreement_level = case_when(
      difference == 0 ~ "Exact",
      difference == 1 ~ "Adjacent",
      difference >= 2 ~ "Discrepant"
    )
  )

cat("\n=== Agreement Breakdown ===\n")
print(table(disagreement_df$agreement_level))

cat("\n=== Highly Discrepant Cases (>=2 difference) ===\n")
print(disagreement_df %>% filter(difference >= 2))

# ==============================
# 12. Optional: Correlation (supporting evidence)
# ==============================

correlation <- cor(ratings_matrix$rater1, ratings_matrix$rater2, method = "spearman")

cat("\nSpearman correlation:", correlation, "\n")

# ==============================
# 13. Interpretation helper
# ==============================

interpret_kappa <- function(k) {
  if      (k < 0.00) "Poor"
  else if (k < 0.20) "Slight"
  else if (k < 0.40) "Fair"
  else if (k < 0.60) "Moderate"
  else if (k < 0.80) "Substantial"
  else               "Almost perfect"
}

cat("\n=== Interpretation ===\n")
cat("Unweighted Kappa:", interpret_kappa(kappa_unweighted$value), "\n")
cat("Linear Kappa:", interpret_kappa(kappa_linear$value), "\n")
cat("Quadratic Kappa:", interpret_kappa(kappa_quadratic$value), "\n")