# Load necessary libraries
library(dplyr)
library(ggplot2)
library(reshape2)
library(ggpubr)
library(rstatix)

# Read the CSV file
dataset <- read.csv("readability_rank.csv", stringsAsFactors = FALSE)

# Ensure factors
dataset$participant_id <- as.factor(dataset$participant_id)
dataset$condition <- as.factor(dataset$condition)

# View structure
#head(dataset)

dataset %>%
  group_by(condition) %>%
  summarise(
    mean_rank = mean(readability_rank),
    median_rank = median(readability_rank),
    sd_rank = sd(readability_rank),
    .groups = "drop"
  )



# Friedman test
friedman_test_result <- dataset %>%
  friedman_test(readability_rank ~ condition | participant_id)

print(friedman_test_result)

# Post-hoc pairwise comparisons with Bonferroni correction
pairwise_result <- dataset %>%
  pairwise_wilcox_test(readability_rank ~ condition, 
                       paired = TRUE,
                       p.adjust.method = "bonferroni")

print(pairwise_result)


# Effect size for Friedman test
friedman_effsize_result <- dataset %>%
  friedman_effsize(readability_rank ~ condition | participant_id)

print(friedman_effsize_result)


# Pairwise Wilcoxon test with effect size
pairwise_result_with_effsize <- dataset %>%
  wilcox_effsize(readability_rank ~ condition, 
                 paired = TRUE)

print(pairwise_result_with_effsize)

# --- New Code Block for Rank Counts ---
### 📊 Count of Ranks per Condition ###
# This calculates the number of participants who assigned each rank (1, 2, or 3)
# to each of the conditions.
rank_counts <- dataset %>%
  group_by(condition, readability_rank) %>%
  summarise(
    count = n(),
    .groups = "drop"
  )

print(rank_counts)
# --- End New Code Block ---


