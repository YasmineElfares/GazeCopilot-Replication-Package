library(readxl)
library(ARTool)
library(emmeans)
library(tidyverse)
library(effectsize)
library(dplyr)
library(ggplot2)
library(tidyr)

# --- Data Loading and Initial Setup ---

dataset_raw <- read.csv("C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/comprehension_accuracy.csv", stringsAsFactors = FALSE, check.names = FALSE)   # preserves column names with - and +

dataset_raw$condition <- factor(dataset_raw$condition,
                                levels = c(1, 2, 3),
                                labels = c("C1", "C2", "C3"))
dataset_raw$version <- factor(dataset_raw$version,
                              levels = c("messy", "refactored"))

# ============================================================
# Define the three score columns to analyse
# ============================================================
score_columns <- c(
  "comprehension_accuracy",
  "comprehension_accuracy_-20",
  "comprehension_accuracy_+20"
)

# ============================================================
# Helper: run the full pipeline for one score column
# ============================================================
run_analysis <- function(dataset, score_col) {
  
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("ANALYSIS FOR SCORE COLUMN:", score_col, "\n")
  cat(strrep("=", 70), "\n\n")
  
  # Rename the chosen score column to a generic name so the rest of
  # the code is identical across runs.
  dataset <- dataset %>% rename(score = all_of(score_col))
  
  # --- Score Transitions ---
  
  score_summary <- dataset %>%
    group_by(participant_id, condition, version) %>%
    summarise(total_score = sum(as.numeric(score)), .groups = "drop")
  
  score_pivot <- score_summary %>%
    pivot_wider(names_from = version, values_from = total_score) %>%
    ungroup() %>%
    mutate(messy = as.numeric(messy),
           refactored = as.numeric(refactored))
  
  score_transition_data <- score_pivot %>%
    mutate(transition = paste(messy, "->", refactored))
  
  desired_transitions_to_plot <- c(
    "0 -> 0", "0 -> 1", "0 -> 2",
    "1 -> 1", "1 -> 2",
    "2 -> 2"
  )
  
  transition_counts_for_plot <- score_transition_data %>%
    filter(transition %in% desired_transitions_to_plot) %>%
    group_by(condition, transition) %>%
    summarise(count = n(), .groups = "drop")
  
  transition_counts_for_plot$transition <- factor(
    transition_counts_for_plot$transition,
    levels = desired_transitions_to_plot
  )
  
  transition_counts_for_plot$condition_label <- factor(
    transition_counts_for_plot$condition,
    levels = c("C1", "C2", "C3"),
    labels = c("Standard Copilot", "Real-time GazeCopilot", "Pre-set GazeCopilot")
  )
  
  transition_counts_for_plot_complete <- transition_counts_for_plot %>%
    complete(condition_label, transition, fill = list(count = 0))
  
  cat("--- Transition Counts for Plotting (Complete Data) ---\n")
  print(transition_counts_for_plot_complete)
  
  # --- Transition Plot ---
  
  custom_colors <- c(
    "Standard Copilot"       = "#1F78B4",
    "Real-time GazeCopilot"  = "#FFD700",
    "Pre-set GazeCopilot"    = "#33A02C"
  )
  
  plot_transitions_enhanced <- ggplot(
    transition_counts_for_plot_complete,
    aes(x = transition, y = count, fill = condition_label)
  ) +
    geom_bar(stat = "identity",
             position = position_dodge(width = 0.8),
             width = 0.7,
             color = "grey30") +
    labs(
      title = paste("Score Transitions –", score_col),
      x = "Comprehension Score Change",
      y = "Number of Participants",
      fill = "Interaction Mode"
    ) +
    scale_fill_manual(values = custom_colors) +
    scale_x_discrete(
      labels = desired_transitions_to_plot,
      breaks = desired_transitions_to_plot
    ) +
    theme_minimal() +
    theme(
      plot.title      = element_text(hjust = 0.5, size = 16),
      axis.title.x    = element_text(size = 14, margin = margin(t = 10)),
      axis.title.y    = element_text(size = 14, margin = margin(r = 10)),
      axis.text.x     = element_text(size = 12),
      axis.text.y     = element_text(size = 12),
      legend.title    = element_text(size = 13),
      legend.text     = element_text(size = 12),
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_line(color = "grey90"),
      panel.grid.minor.y = element_blank(),
      plot.margin     = unit(c(1, 1, 1, 1), "cm")
    ) +
    geom_vline(
      xintercept = seq(1.5, length(desired_transitions_to_plot) - 0.5, by = 1),
      color = "grey70", linetype = "dashed", linewidth = 0.5
    ) +
    ylim(0, max(transition_counts_for_plot_complete$count) * 1.1)
  
  print(plot_transitions_enhanced)
  
  # Optionally save the plot (uncomment and adjust path as needed):
  # safe_name <- gsub("[^A-Za-z0-9]", "_", score_col)
  # ggsave(paste0("transitions_", safe_name, ".png"),
  #        plot_transitions_enhanced, width = 10, height = 6)
  
  # --- Improvement Summary ---
  
  score_pivot$improvement <- score_pivot$refactored - score_pivot$messy
  
  improvement_summary_by_condition <- score_pivot %>%
    group_by(condition) %>%
    summarise(
      mean_improvement = mean(improvement),
      sd_improvement   = sd(improvement),
      .groups = "drop"
    )
  
  cat("\n--- Improvement Summary Analysis (Overall) ---\n")
  cat("Mean and SD of Improvement (Refactored - Messy) by condition:\n")
  print(improvement_summary_by_condition)
  
  # --- ART-ANOVA ---
  
  art_model    <- art(score ~ condition * version + (1 | participant_id),
                      data = dataset)
  anova_results <- anova(art_model)
  cat("\n--- ART-ANOVA Results ---\n")
  print(anova_results)
  
  lm_model        <- artlm(art_model, "condition:version")
  emmeans_results <- emmeans(lm_model,
                             pairwise ~ condition:version,
                             adjust = "bonferroni")
  contrast_summary <- summary(emmeans_results$contrasts)
  
  # --- Rank-Biserial Effect Sizes ---
  
  aligned_data <- dataset %>%
    mutate(
      interaction     = interaction(condition, version),
      aligned_response = art_model$aligned[["condition:version"]]
    )
  
  compute_rb <- function(contrast_str, data) {
    groups <- str_split(contrast_str, " - ", simplify = TRUE)
    g1 <- str_replace_all(groups[1], " ", ".")
    g2 <- str_replace_all(groups[2], " ", ".")
    
    x <- data %>% filter(interaction == g1) %>% pull(aligned_response)
    y <- data %>% filter(interaction == g2) %>% pull(aligned_response)
    
    if (length(x) == 0 || length(y) == 0) return(NA_real_)
    
    effectsize::rank_biserial(x, y)$r
  }
  
  contrast_summary$rbiserial <- sapply(
    contrast_summary$contrast, compute_rb, data = aligned_data
  )
  
  cat("\n--- Contrast Summary with Rank-Biserial Correlation ---\n")
  print(contrast_summary)
  
  # --- Data Structure Verification ---
  
  cat("\nRows fed into ART ANOVA:", nrow(dataset), "\n")
  cat("Outcome values:", sort(unique(dataset$score)), "\n")
  cat("Rows per participant x condition x version:\n")
  print(
    dataset %>%
      group_by(participant_id, condition, version) %>%
      summarise(n = n(), .groups = "drop") %>%
      pull(n) %>%
      table()
  )
}

# ============================================================
# Run analysis for each score column
# ============================================================
for (col in score_columns) {
  run_analysis(dataset_raw, col)
}



