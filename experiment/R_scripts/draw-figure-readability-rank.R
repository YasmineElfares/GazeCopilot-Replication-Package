# Load required libraries
library(tidyverse)

# Read the data from CSV file
data <- read.csv("readability_rank.csv", stringsAsFactors = FALSE)

# Convert columns to appropriate types
data$condition <- as.factor(data$condition)
data$readability_rank <- as.numeric(data$readability_rank)

# Remove rows with missing readability_rank
data_clean <- data %>% drop_na(readability_rank)

# Calculate the distribution of ranks per condition
distribution <- data_clean %>%
  group_by(condition, readability_rank) %>%
  summarise(count = n(), .groups = 'drop')

# ---- Calculate and print percentage best/worst ----
# Total number of participants (assuming each ranked all 3 conditions)
num_participants <- length(unique(data_clean$participant_id))

# Filter for best (1) and worst (3) ranks
best_worst_percentages <- data_clean %>%
  filter(readability_rank %in% c(1, 3)) %>%
  group_by(condition, readability_rank) %>%
  summarise(count = n(), .groups = 'drop') %>%
  mutate(percentage = round(100 * count / num_participants, 1)) %>%
  arrange(readability_rank, desc(percentage))

# Print results
cat("\nPercentage of participants who ranked each condition as BEST (rank 1) or WORST (rank 3):\n")
print(best_worst_percentages)

# ---- Plot distribution as a grouped bar chart (UPDATED with borders) ----
# Define custom colors to match the 2nd script:
# 1 -> Standard Copilot -> Deep Blue
# 2 -> Real-time GazeCopilot -> Vivid Yellow/Orange
# 3 -> Pre-set GazeCopilot -> Sharp Green
custom_colors <- c(
  "1" = "#1F78B4",      # Standard Copilot
  "2" = "#FFD700",      # Real-time GazeCopilot
  "3" = "#33A02C"       # Pre-set GazeCopilot
)

ggplot(distribution, aes(x = factor(readability_rank), y = count, fill = condition)) +
  geom_bar(stat = "identity", position = "dodge", color = "grey30") + # Added color for borders
  # Use new colors and new labels from the 2nd script
  scale_fill_manual(values = custom_colors,
                    labels = c("1" = "Standard Copilot", 
                               "2" = "Real-time GazeCopilot", 
                               "3" = "Pre-set GazeCopilot")) +
  labs(title = "",
       x = "Readability Rank",
       y = "Number of Participants",
       fill = "Interaction Mode") +
  theme_minimal(base_size = 16) +
  theme(axis.text.x = element_text(angle = 0, hjust = 1))