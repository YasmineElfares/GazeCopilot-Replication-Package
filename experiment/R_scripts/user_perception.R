# Load libraries
library(tidyverse)
library(rstatix)
library(reshape2)

# Read the CSV file
dataset <- read.csv("C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/user_perception.csv",
                      stringsAsFactors = FALSE)


# Convert to factors
dataset$participant_id <- as.factor(dataset$participant_id)
dataset$condition <- as.factor(dataset$condition)

# Reshape to long format
data_long <- dataset %>%
  pivot_longer(cols = starts_with("Q"),
               names_to = "question",
               values_to = "response")

# Descriptive stats: mean, SD, median
desc_stats <- data_long %>%
  group_by(condition, question) %>%
  summarise(
    mean = mean(response, na.rm = TRUE),
    sd = sd(response, na.rm = TRUE),
    median = median(response, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

print(desc_stats, n = Inf)

# Initialize results storage
friedman_results <- list()
posthoc_results <- list()
effect_sizes <- list()
questions <- unique(data_long$question)

# Loop over each question
for (q in questions) {
  df_q <- data_long %>% filter(question == q) %>% drop_na(response)
  
  # Friedman test
  friedman_res <- friedman_test(df_q, response ~ condition | participant_id)
  cat("\nFriedman test for", q, ":\n")
  print(friedman_res)
  friedman_results[[q]] <- friedman_res
  
  # ---- Calculate Kendall's W (effect size for Friedman test) ----
  wide_df <- df_q %>%
    select(participant_id, condition, response) %>%
    pivot_wider(names_from = condition, values_from = response)
  
  chi_sq <- friedman_res$statistic
  n <- nrow(wide_df)
  k <- ncol(wide_df) - 1
  kendalls_w <- as.numeric(chi_sq / (n * (k - 1)))
  cat("Kendall's W for", q, ":", round(kendalls_w, 3), "\n")
  
  # ---- Post-hoc tests if significant ----
  p_val <- friedman_res$p
  if (!is.na(p_val) && p_val < 0.05) {
    posthoc <- df_q %>%
      pairwise_wilcox_test(response ~ condition, paired = TRUE, p.adjust.method = "holm") %>%
      add_significance("p.adj")
    
    cat("\nPost-hoc Wilcoxon tests for", q, ":\n")
    print(posthoc)
    
    # Effect sizes for pairwise comparisons
    eff_size <- df_q %>%
      wilcox_effsize(response ~ condition, paired = TRUE)
    
    # Merge with posthoc
    posthoc_with_effsize <- posthoc %>%
      left_join(eff_size, by = c("group1", "group2", ".y."))
    
    posthoc_results[[q]] <- posthoc_with_effsize
    
    cat("\nPost-hoc results with effect sizes (rank-biserial r) for", q, ":\n")
    print(posthoc_with_effsize)
    
    # Store effect size table
    effect_sizes[[q]] <- list(
      kendalls_w = kendalls_w,
      pairwise = posthoc_with_effsize
    )
  } else {
    # Store only Kendall's W if no post hoc tests
    effect_sizes[[q]] <- list(
      kendalls_w = kendalls_w,
      pairwise = NULL
    )
  }
}


# ==== SENSITIVITY CHECK: CLMM with Snippet Random Effect (Addresses Reviewer Comment 9) ====

library(ordinal)
library(emmeans)

# Ensure snippet_id exists and is a factor
if (!"snippet_id" %in% colnames(dataset)) {
  stop("Column 'snippet_id' not found.")
}
dataset$snippet_id <- as.factor(dataset$snippet_id)

# Reshape including snippet_id
data_long_snippet <- dataset %>%
  pivot_longer(cols = starts_with("Q"),
               names_to = "question",
               values_to = "response") %>%
  drop_na(response) %>%
  mutate(response = factor(response, ordered = TRUE))

cat("\n\n======================================\n")
cat("SENSITIVITY CHECK: CLMM with Snippet as Random Effect\n")
cat("Note: snippet_id and condition are structurally confounded by design.\n")
cat("This check assesses whether condition effects hold after accounting\n")
cat("for any residual snippet-level variance.\n")
cat("======================================\n")

for (q in questions) {
  
  cat("\n======================================\n")
  cat("CLMM Sensitivity Check:", q, "\n")
  cat("======================================\n")
  
  df_q_snippet <- data_long_snippet %>% filter(question == q)
  
  # Fit CLMM with both participant and snippet as random intercepts
  clmm_model <- tryCatch({
    clmm(response ~ condition + 
           (1 | participant_id) + 
           (1 | snippet_id),
         data = df_q_snippet,
         link = "logit")
  }, error = function(e) {
    cat("ERROR fitting CLMM for", q, ":", conditionMessage(e), "\n")
    return(NULL)
  })
  
  if (!is.null(clmm_model)) {
    cat("\n--- CLMM Summary:", q, "---\n")
    print(summary(clmm_model))
    
    # Likelihood ratio test against null model
    clmm_null <- tryCatch({
      clmm(response ~ 1 + 
             (1 | participant_id) + 
             (1 | snippet_id),
           data = df_q_snippet,
           link = "logit")
    }, error = function(e) {
      cat("ERROR fitting null CLMM for", q, ":", conditionMessage(e), "\n")
      return(NULL)
    })
    
    if (!is.null(clmm_null)) {
      cat("\n--- Likelihood Ratio Test:", q, "---\n")
      print(anova(clmm_null, clmm_model))
    }
    
    # Pairwise comparisons
    cat("\n--- CLMM Pairwise Comparisons (Bonferroni):", q, "---\n")
    emm <- tryCatch({
      emmeans(clmm_model, pairwise ~ condition, adjust = "bonferroni")
    }, error = function(e) {
      cat("ERROR in emmeans for", q, ":", conditionMessage(e), "\n")
      return(NULL)
    })
    
    if (!is.null(emm)) print(summary(emm$contrasts))
  }
}

