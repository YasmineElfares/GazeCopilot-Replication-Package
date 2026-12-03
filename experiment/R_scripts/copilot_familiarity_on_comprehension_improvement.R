# Load necessary libraries
library(dplyr)
library(ggplot2)
library(reshape2)
library(ggpubr)
library(rstatix)

# -----------------------------------------------------------------------------
# Load data
# -----------------------------------------------------------------------------
comprehension <- read.csv("comprehension_accuracy.csv",
                                     stringsAsFactors = FALSE)


familiarity <- read.csv("copilot_familiarity.csv",
                                 stringsAsFactors = FALSE)

# -----------------------------------------------------------------------------
# Step 1: Compute comprehension improvement per participant per condition
#         improvement = sum(Q1+Q2 refactored) - sum(Q1+Q2 messy)
#         Range: -2 to +2
# -----------------------------------------------------------------------------
participant_scores <- comprehension %>%
  group_by(participant_id, condition, version) %>%
  summarise(version_total = sum(comprehension_accuracy), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = version, values_from = version_total) %>%
  mutate(
    improvement = as.integer(refactored - messy),        # cast to integer
    Condition   = factor(condition, levels = c(1, 2, 3),
                         labels = c("standard", "gaze", "gazeAndText"))
  ) %>%
  select(-condition)

# Sanity check: exactly 1 row per participant per condition
stopifnot(all(participant_scores %>% count(participant_id, Condition) %>% pull(n) == 1))

# -----------------------------------------------------------------------------
# Step 2: Merge with Copilot familiarity
# -----------------------------------------------------------------------------
dataset <- participant_scores %>%
  left_join(familiarity, by = "participant_id") %>%
  mutate(
    participant_id          = as.factor(participant_id),
    copilot_familiarity     = as.factor(copilot_familiarity),
    copilot_familiarity_lbl = ifelse(copilot_familiarity == 1, "Familiar", "Unfamiliar")
  )

# Sanity check: each participant appears exactly 3 times
stopifnot(all(dataset %>% count(participant_id) %>% pull(n) == 3))

# -----------------------------------------------------------------------------
# Step 3: Summary of improvement by Copilot familiarity group and condition
# -----------------------------------------------------------------------------
improvement_summary <- dataset %>%
  group_by(copilot_familiarity_lbl, Condition) %>%
  summarise(
    n                  = n(),
    mean_improvement   = mean(improvement),
    median_improvement = median(improvement),
    sd_improvement     = sd(improvement),
    .groups            = "drop"
  )

print(improvement_summary)

# -----------------------------------------------------------------------------
# Step 4: Friedman test — separately per familiarity group
# -----------------------------------------------------------------------------
for (grp in c("Familiar", "Unfamiliar")) {
  cat("\n===", grp, "===\n")
  grp_data <- dataset %>% filter(copilot_familiarity_lbl == grp)
  cat("n participants:", n_distinct(grp_data$participant_id), "\n")
  
  # Verify unreplicated complete block design
  obs_check <- grp_data %>% count(participant_id, Condition) %>% pull(n)
  if (any(obs_check != 1)) {
    cat("WARNING: design is not unreplicated — check for duplicate rows\n")
    next
  }
  
  friedman_result <- grp_data %>%
    friedman_test(improvement ~ Condition | participant_id)
  print(friedman_result)
  
  effsize_result <- grp_data %>%
    friedman_effsize(improvement ~ Condition | participant_id)
  print(effsize_result)
  
  if (friedman_result$p < 0.05) {
    cat("Significant — running post-hoc pairwise Wilcoxon tests\n")
    pairwise_result <- grp_data %>%
      pairwise_wilcox_test(improvement ~ Condition,
                           paired = TRUE,
                           p.adjust.method = "bonferroni")
    print(pairwise_result)
    
    effsize_pairwise <- grp_data %>%
      wilcox_effsize(improvement ~ Condition, paired = TRUE)
    print(effsize_pairwise)
  } else {
    cat("Not significant — skipping post-hoc tests\n")
  }
}