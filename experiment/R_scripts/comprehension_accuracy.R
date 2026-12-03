library(readxl)
library(ARTool)
library(emmeans)
library(tidyverse)
library(effectsize)
library(dplyr) # Already loaded via tidyverse, but kept for clarity
library(ggplot2) # Already loaded via tidyverse, but kept for clarity
library(tidyr) # Already loaded via tidyverse, but kept for clarity

# --- Data Loading and Initial Setup ---

# Load data
# FIX 1: Removed 'stringsAsFactors = FALSE' as the default is FALSE in modern R.
# FIX 2: Replaced absolute file paths with relative paths.
# NOTE: Ensure 'comprehension_accuracy.csv' and 'copilot_familiarity.xlsx' are in your working directory.
dataset <- read.csv("comprehension_accuracy.csv") 

copilot_data <- read_excel("copilot_familiarity.xlsx")

dataset$condition <- factor(dataset$condition, levels = c(1, 2, 3), labels = c("C1", "C2", "C3"))
dataset$version <- factor(dataset$version, levels = c("messy", "refactored"))

# --- Calculation of Score Transitions ---

# Calculate total score for each participant/condition/version (sum of Q1 and Q2)
score_summary <- dataset %>%
  group_by(participant_id, condition, version) %>%
  summarise(total_score = sum(as.numeric(comprehension_accuracy)), .groups = 'drop')

# Pivot the data to have messy and refactored scores as separate columns
score_pivot <- score_summary %>%
  pivot_wider(names_from = version, values_from = total_score) %>%
  ungroup() %>%
  mutate(messy = as.numeric(messy),
         refactored = as.numeric(refactored))

# Create a transition label for each participant/condition
score_transition_data <- score_pivot %>%
  mutate(
    transition = paste(messy, "->", refactored)
  )

# Define the full set of desired transitions to plot
desired_transitions_to_plot <- c("0 -> 0", "0 -> 1", "0 -> 2", 
                                 "1 -> 1", "1 -> 2", 
                                 "2 -> 2")

# Count the frequency of each desired transition by condition
transition_counts_for_plot <- score_transition_data %>%
  filter(transition %in% desired_transitions_to_plot) %>%
  group_by(condition, transition) %>%
  summarise(
    count = n(),
    .groups = 'drop'
  )

# Reorder the transition factor for a clear plot order
transition_counts_for_plot$transition <- factor(transition_counts_for_plot$transition,
                                                levels = desired_transitions_to_plot)

# --- START: Updated Data Prep for Plotting (New Labels and Completing Zeros) ---

# 1. Rename the 'condition' levels to match the desired new legend labels
transition_counts_for_plot$condition_label <- factor(transition_counts_for_plot$condition,
                                                     levels = c("C1", "C2", "C3"),
                                                     labels = c("Standard Copilot", "Real-time GazeCopilot", "Pre-set GazeCopilot"))

# 2. Ensure all combinations of condition_label and transition exist, filling missing counts with 0
# This is crucial for drawing "empty" bars for 0 counts (like Standard Copilot 1->1)
transition_counts_for_plot_complete <- transition_counts_for_plot %>%
  complete(condition_label, transition, fill = list(count = 0))

# --- END: Updated Data Prep for Plotting ---

# Print the result for verification
cat("\n--- Transition Counts for Plotting (Complete Data) ---\n")
print(transition_counts_for_plot_complete)
## 📊 Enhanced Comprehension Score Transition Graph

# Define the Custom Color Palette (Blue for Standard, Yellow for Real-time, Green for Pre-set)
custom_colors <- c(
  "Standard Copilot" = "#1F78B4",        # Deep Blue
  "Real-time GazeCopilot" = "#FFD700",      # Vivid Yellow/Orange
  "Pre-set GazeCopilot" = "#33A02C"        # Sharp Green
)

# Define the full set of desired transitions for x-axis order
desired_transitions_to_plot <- c("0 -> 0", "0 -> 1", "0 -> 2", 
                                 "1 -> 1", "1 -> 2", 
                                 "2 -> 2")

# Create the enhanced grouped bar chart
plot_transitions_enhanced <- ggplot(transition_counts_for_plot_complete, 
                                    aes(x = transition, y = count, fill = condition_label)) + 
  
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8), 
           width = 0.7, 
           color = "grey30") + 
  
  labs(
    title = "", 
    x = "Comprehension Score Change", 
    y = "Number of Participants",
    fill = "Interaction Mode"
  ) +
  
  # --- Custom Fill Colors (Blue, Yellow, Green) ---
  scale_fill_manual(values = custom_colors) +
  
  scale_x_discrete(
    labels = desired_transitions_to_plot,
    breaks = desired_transitions_to_plot
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16),
    axis.title.x = element_text(size = 14, margin = margin(t = 10)),
    axis.title.y = element_text(, size = 14, margin = margin(r = 10)),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    legend.title = element_text(size = 13),
    legend.text = element_text(size = 12),
    
    # Gridline styling
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"), 
    panel.grid.minor.y = element_blank(),
    
    plot.margin = unit(c(1, 1, 1, 1), "cm") 
  ) +
  
  # --- Manual Vertical Dotted Lines (Between categories) ---
  geom_vline(xintercept = seq(1.5, length(desired_transitions_to_plot) - 0.5, by = 1), 
             color = "grey70", 
             linetype = "dashed", 
             linewidth = 0.5) +
  
  ylim(0, max(transition_counts_for_plot_complete$count) * 1.1) 

# Display the plot
print(plot_transitions_enhanced)

# Optionally save the plot
# ggsave("enhanced_score_transitions_plot.png", plot_transitions_enhanced, width = 10, height = 6)
# ---------------------------------------------------------------------------------

# --- Rest of Original Analysis (Unchanged) ---

# 1. Calculate the improvement for each participant-condition pair
score_pivot$improvement <- score_pivot$refactored - score_pivot$messy

# 2. Calculate the mean and standard deviation of improvement for each condition
improvement_summary_by_condition <- score_pivot %>%
  group_by(condition) %>%
  summarise(
    mean_improvement = mean(improvement),
    sd_improvement = sd(improvement),
    .groups = 'drop'
  )

# Print the result for mean and standard deviation of improvement
cat("\n--- Improvement Summary Analysis (Overall) ---\n")
cat("Mean and Standard Deviation of Improvement (Refactored Score - Messy Score) by condition:\n")
print(improvement_summary_by_condition)

# --- Original section: ART-ANOVA Analysis ---

# Fit ART model
art_model <- art(comprehension_accuracy ~ condition * version + (1 | participant_id), data = dataset)

# Run ANOVA on ART model
anova_results <- anova(art_model)
print(anova_results)

# Fit linear model on the aligned rank transformed data
lm_model <- artlm(art_model, "condition:version")

# Run emmeans on this model
emmeans_results <- emmeans(lm_model, pairwise ~ condition:version, adjust = "bonferroni")
contrast_summary <- summary(emmeans_results$contrasts)


# Extract aligned responses for condition:version interaction
aligned_data <- dataset %>%
  mutate(
    interaction = interaction(condition, version),
    aligned_response = art_model$aligned[["condition:version"]]
  )

# Function to compute rank-biserial for a given contrast
compute_rb <- function(contrast_str, data) {
  groups <- str_split(contrast_str, " - ", simplify = TRUE)
  g1 <- str_replace_all(groups[1], " ", ".")
  g2 <- str_replace_all(groups[2], " ", ".")
  
  x <- data %>% filter(interaction == g1) %>% pull(aligned_response)
  y <- data %>% filter(interaction == g2) %>% pull(aligned_response)
  
  if (length(x) == 0 || length(y) == 0) {
    return(NA_real_)
  }
  
  # Ensure the effectsize package is loaded for rank_biserial
  rb <- effectsize::rank_biserial(x, y)$r
  return(rb)
}


# Compute rbiserial for all contrasts
contrast_summary$rbiserial <- sapply(contrast_summary$contrast, compute_rb, data = aligned_data)

# Print final output
cat("\nContrast summary with directly computed rank-biserial correlation:\n")
print(contrast_summary)