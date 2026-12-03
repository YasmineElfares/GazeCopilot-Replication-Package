# Load required libraries
library(tidyverse)
library(ggpubr)
library(ggplot2)
library(cowplot)
library(grid)

# Read the CSV file
data <- read.csv("comprehension_time.csv", stringsAsFactors = FALSE)

# Function to convert "MM:SS" to total minutes
convert_to_minutes <- function(time_str) {
  if (is.na(time_str) || time_str == "") return(NA)
  parts <- strsplit(time_str, ":")[[1]]
  minutes <- as.numeric(parts[1])
  seconds <- as.numeric(parts[2])
  return(minutes + (seconds / 60))
}

# Apply conversion
data$comprehension_minutes <- sapply(data$comprehension_time, convert_to_minutes)
data$comprehension_accuracy_Q1 <- as.numeric(data$comprehension_accuracy_Q1)
data$comprehension_accuracy_Q2 <- as.numeric(data$comprehension_accuracy_Q2)
data$total_correct <- data$comprehension_accuracy_Q1 + data$comprehension_accuracy_Q2
# Removed: data$efficiency_score <- data$total_correct / data$comprehension_minutes

# Convert condition and code_version to factors
data$condition <- factor(data$condition,
                         levels = c("1", "2", "3"),
                         labels = c("Standard Copilot", "Real-time GazeCopilot", "Pre-set GazeCopilot"))

data$version <- as.factor(data$version)

# Create interaction label for custom coloring and ordering
data$group <- interaction(data$condition, data$version, sep = "_")

# Set the desired factor order for group
data$group <- factor(data$group, levels = c(
  "Standard Copilot_messy", "Standard Copilot_refactored",
  "Real-time GazeCopilot_messy", "Real-time GazeCopilot_refactored",
  "Pre-set GazeCopilot_messy", "Pre-set GazeCopilot_refactored"
))

# Define the new custom fill colors per group, derived from the reference script's palette
# Base colors: Standard=#1F78B4 (Blue), Real-time=#FFD700 (Yellow), Pre-set=#33A02C (Green)
fill_colors <- c(
  # Standard Copilot (Blue Palette)
  "Standard Copilot_messy" = "#1F78B4",      # Darker Blue (Base)
  "Standard Copilot_refactored" = "#A6CEE3", # Lighter Blue (Original Light Blue from prior script, for good contrast)
  
  # Real-time GazeCopilot (Yellow/Orange Palette)
  "Real-time GazeCopilot_messy" = "#FFD700",      # Darker Yellow (Base)
  "Real-time GazeCopilot_refactored" = "#FFFACD", # Lighter Yellow/Orange (Original Light Orange from prior script)
  
  # Pre-set GazeCopilot (Green Palette)
  "Pre-set GazeCopilot_messy" = "#33A02C",       # Darker Green (Base)
  "Pre-set GazeCopilot_refactored" = "#B2DF8A"  # Lighter Green (Original Light Green from prior script)
)


# Plot with ordered fill and spacing for comprehension time
rq1Plot_time <- ggplot(data, aes(x = condition, y = comprehension_minutes, fill = group)) +
  geom_boxplot(position = position_dodge(width = 0.9)) +
  scale_fill_manual(values = fill_colors,
                    labels = c(
                      "Standard Copilot_messy" = "Standard Copilot - Messy",
                      "Standard Copilot_refactored" = "Standard Copilot - Refactored",
                      "Real-time GazeCopilot_messy" = "Real-time GazeCopilot - Messy",
                      "Real-time GazeCopilot_refactored" = "Real-time GazeCopilot - Refactored",
                      "Pre-set GazeCopilot_messy" = "Pre-set GazeCopilot - Messy",
                      "Pre-set GazeCopilot_refactored" = "Pre-set GazeCopilot - Refactored"
                    )) +
  labs(
    title = "",
    x = "",
    y = "Time",
    fill = "Interaction Mode & Code Version"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(size = 11),
    axis.title = element_text(size = 13),
    axis.text.x = element_blank(),
    axis.text = element_text(size = 13),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12)
  )

# Removed: Plot boxplot for efficiency score (rq1Plot_efficiency)
# Removed: ggplot(...) for efficiency_score

# Read the CSV file "comprehension confidence"
dataset <- read.csv("C:/Users/2956717E/IdeaProjects/GazeCopilot-Replication_Package/GazeCopilot-TOSEM/experiment/data/comprehension_confidence.csv", stringsAsFactors = FALSE)


# Convert variables to appropriate types
dataset <- dataset %>%
  mutate(
    participant_id = as.factor(participant_id),
    condition = as.factor(condition),
    version = as.factor(version),
    comprehension_confidence = as.numeric(comprehension_confidence)
  )


# Prepare dataset for comprehension confidence
dataset$condition <- factor(dataset$condition,
                            levels = c("1", "2", "3"),
                            labels = c("Standard Copilot", "Real-time GazeCopilot", "Pre-set GazeCopilot"))
dataset$version <- as.factor(dataset$version)

# Create interaction group
dataset$group <- interaction(dataset$condition, dataset$version, sep = "_")

# Define custom group order
dataset$group <- factor(dataset$group, levels = c(
  "Standard Copilot_messy", "Standard Copilot_refactored",
  "Real-time GazeCopilot_messy", "Real-time GazeCopilot_refactored",
  "Pre-set GazeCopilot_messy", "Pre-set GazeCopilot_refactored"
))


# Plot comprehension confidence boxplot
rq1Plot_confidence <- ggplot(dataset, aes(x = condition, y = comprehension_confidence, fill = group)) +
  geom_boxplot(position = position_dodge(width = 0.9), outlier.size = 1, alpha = 0.9) +
  scale_fill_manual(values = fill_colors,
                    labels = c(
                      "Standard Copilot_messy" = "Standard Copilot - Messy",
                      "Standard Copilot_refactored" = "Standard Copilot - Refactored",
                      "Real-time GazeCopilot_messy" = "Real-time GazeCopilot - Messy",
                      "Real-time GazeCopilot_refactored" = "Real-time GazeCopilot - Refactored",
                      "Pre-set GazeCopilot_messy" = "Pre-set GazeCopilot - Messy",
                      "Pre-set GazeCopilot_refactored" = "Pre-set GazeCopilot - Refactored"
                    )) +
  labs(
    title = "",
    x = "",
    y = "Confidence",
    fill = "Interaction Mode & Code Version"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.title = element_text(size = 13),
    axis.text.x = element_blank(),
    axis.text = element_text(size = 13),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )


# Read the CSV file
data_complexity <- read.csv("C:/Users/2956717E/IdeaProjects/GazeCopilot-Replication_Package/GazeCopilot-TOSEM/experiment/data/code_cognitive_complexity.csv")


# Define custom color scheme (using the three base colors from the reference script)
custom_colors <- c(
  "Standard Copilot" = "#1F78B4",      # Standard - Deep Blue
  "Real-time GazeCopilot" = "#FFFACD",   # Gaze - Vivid Yellow/Orange
  "Pre-set GazeCopilot" = "#33A02C" # Gaze + Text - Sharp Green
)

# Map condition numbers to labels
data_complexity$condition_label <- factor(data_complexity$condition,
                                          levels = c(1, 2, 3),
                                          labels = c("Standard Copilot", "Real-time GazeCopilot", "Pre-set GazeCopilot"))

# Create the boxplot with custom colors
rq1Plot_cognitive <- ggplot(data_complexity, aes(x = condition_label, y = code_cognitive_complexity, fill = condition_label)) +
  geom_boxplot(color = "black") +
  scale_fill_manual(values = custom_colors) +
  labs(title = "",
       x = "",
       y = "Cognitive Complexity") +
  theme_minimal(base_size = 10) +
  theme(
    axis.title = element_text(size = 13),
    axis.text = element_text(size = 13),
    axis.text.x = element_blank(),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )


# Remove legends from individual plots
rq1Plot_time_nolegend <- rq1Plot_time + theme(legend.position = "none")
# Removed: rq1Plot_efficiency_nolegend
rq1Plot_confidence_nolegend <- rq1Plot_confidence + theme(legend.position = "none")
rq1Plot_cognitive_nolegend <- rq1Plot_cognitive + theme(legend.position = "none")

# Extract legend from one plot
legend_shared <- get_legend(
  rq1Plot_time + theme(
    legend.position = "right",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 9),
    legend.spacing = unit(7, "pt"),      # Reduce space between items
    legend.key.size = unit(12, "pt")     # Reduce size of boxes
  )
)

label_row <- plot_grid(
  ggdraw() + draw_label("(a)", hjust = 0.5, vjust = 4, fontface = "bold", size = 12),
  # Changed label (b) to (b) for confidence
  ggdraw() + draw_label("(b)", hjust = 0.5, vjust = 4, fontface = "bold", size = 12),
  # Changed label (c) to (c) for cognitive complexity
  ggdraw() + draw_label("(c)", hjust = 0.5, vjust = 4, fontface = "bold", size = 12),
  # Removed: ggdraw() + draw_label("(b)", hjust = 0.5, vjust = 4, fontface = "bold", size = 12), # Original label for efficiency
  nrow = 1,
  rel_widths = c(1, 1, 1) # Adjusted for 3 plots
)


# Combine plots (no legend)
plot_row <- plot_grid(
  rq1Plot_time_nolegend, rq1Plot_confidence_nolegend, rq1Plot_cognitive_nolegend,
  # Removed: rq1Plot_efficiency_nolegend
  nrow = 1,
  align = 'h',
  rel_widths = c(1, 1, 1) # Adjusted for 3 plots
)

# Stack labels above plots
plots_with_labels <- plot_grid(
  label_row,
  plot_row,
  ncol = 1,
  rel_heights = c(0.06, 0.1)  # Adjust height of label row
)

# Combine with legend on right
final_plot <- plot_grid(
  plots_with_labels,
  legend_shared,
  ncol = 2,
  rel_widths = c(3, 0.8) # Adjusted width for spacing (3 plots, so 3 for plots, 0.8 for legend)
)

# Display the final result
print(final_plot)

# ---- Summary Stats: Mean and Median per Condition ----
summary_stats <- data %>%
  group_by(condition) %>%
  summarise(
    mean_time = mean(comprehension_minutes, na.rm = TRUE),
    median_time = median(comprehension_minutes, na.rm = TRUE)
    # Removed: mean_efficiency and median_efficiency
  )

# Print summary stats
print("Mean and Median Comprehension Time per Condition:")
print(summary_stats)