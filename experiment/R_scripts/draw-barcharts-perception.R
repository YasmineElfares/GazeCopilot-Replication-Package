# Load necessary libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Read the CSV file
data <- read.csv("user_perception.csv", stringsAsFactors = FALSE)

# Map condition labels
data$condition_label <- factor(data$condition,
                               levels = c(1, 2, 3),
                               labels = c("Standard Copilot", "Real-time GazeCopilot", "Pre-set GazeCopilot"))

# Specify relevant questions
questions <- c("Q1_understandability", "Q2_minimal_manual_edits", "Q3_control", 
               "Q4_control_satisfaction", "Q5_ownership", 
               "Q6_intuitiveness", "Q7_speed")

# Reshape to long format
long_data <- data %>%
  select(participant_id, condition_label, all_of(questions)) %>%
  pivot_longer(cols = all_of(questions), names_to = "question", values_to = "response")

# Clean question labels
long_data$question_clean <- gsub("Q[0-9]+_", "", long_data$question)

# Count responses
response_counts <- long_data %>%
  group_by(condition_label, question_clean, response) %>%
  summarise(count = n(), .groups = "drop")

## Define Likert scale colors
#likert_colors <- c(
#  "1" = "#FF6384",  # Not at all - pink
#  "2" = "#FFD700",  # Slightly - yellow
#  "3" = "#4BC0C0",  # Moderately - turquoise
#  "4" = "#36A2EB",  # Very - blue
#  "5" = "#D966FF"   # Extremely - purple
#)

likert_colors <- c(
  "1" = "#CAB2D6",  # Pastel lavender
  "2" = "#FFDAB9",  # Pastel peach
  "3" = "#BDECB6",  # Mint green
  "4" = "#FFCCCB",  # Light coral
  "5" = "#D0E1F9"   # Soft sky blue
)
# Plot horizontal bar chart with counts inside bars
ggplot(response_counts, aes(y = question_clean, x = count, fill = factor(response))) +
  geom_bar(stat = "identity", position = "stack", width = 0.6) +
  geom_text(aes(label = count), 
            position = position_stack(vjust = 0.5), 
            size = 3, color = "black") +
  facet_wrap(~condition_label) +
  scale_fill_manual(values = likert_colors,
                    name = "Responses",
                    labels = c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree")) +
  labs(title = "",
       x = "",
       y = "") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.y = element_text(size = 12),
    axis.text.x = element_text(size = 12),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12),
    legend.position = "right",  # <- changed from "top" to "right"
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12),
    strip.text = element_text(size = 12),
    panel.spacing = unit(1.2, "lines")
  )