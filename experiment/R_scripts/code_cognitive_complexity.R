# Load necessary libraries
library(tidyverse)
library(ggpubr)
library(reshape2)
library(rstatix)


# Read the CSV file
data <- read.csv("code_cognitive_complexity.csv",
                 stringsAsFactors = FALSE)

# Convert relevant columns to factors
data$participant_id <- as.factor(data$participant_id)
data$condition <- as.factor(data$condition)

# Reshape data to wide format for Friedman test
wide_data <- dcast(data, participant_id ~ condition, value.var = "code_cognitive_complexity")

# Run the Friedman test
friedman_result <- friedman.test(as.matrix(wide_data[,-1]))

# Print the test result
print(friedman_result)

# ==== Effect size for Friedman test: Kendall's W ====
chi_sq <- friedman_result$statistic
n <- nrow(wide_data)         # number of participants
k <- ncol(wide_data) - 1     # number of conditions

kendalls_w <- as.numeric(chi_sq / (n * (k - 1)))
cat("Kendall's W effect size:", round(kendalls_w, 3), "\n")

library(tidyverse)
library(rstatix)

# Your pairwise Wilcoxon signed-rank test
posthoc <- data %>%
  pairwise_wilcox_test(
    code_cognitive_complexity ~ condition,
    paired = TRUE,
    p.adjust.method = "bonferroni",
    exact = FALSE,
    detailed = TRUE
  ) %>%
  add_significance("p.adj")

# Calculate effect sizes for each pair using wilcox_effsize()
effect_sizes <- data %>%
  wilcox_effsize(
    code_cognitive_complexity ~ condition,
    paired = TRUE
  )

# Merge effect sizes with posthoc results
posthoc_with_effectsize <- posthoc %>%
  left_join(effect_sizes, by = c("group1", "group2", ".y."))

print(posthoc_with_effectsize)


# ==== Descriptive statistics per condition ====
summary_stats <- data %>%
  group_by(condition) %>%
  summarise(
    mean_complexity = mean(code_cognitive_complexity),
    median_complexity = median(code_cognitive_complexity),
    sd_complexity = sd(code_cognitive_complexity),
    .groups = 'drop'
  ) %>%
  arrange(mean_complexity)

# Print summary statistics
print(summary_stats)
