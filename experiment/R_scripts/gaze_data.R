# --- Load Libraries ---
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(afex)
library(emmeans)
library(car) # For Levene's Test (Homogeneity of Variance)
library(rstatix) # For Outlier and Normality helper functions
library(rlang) # For robust tidy evaluation
library(ARTool) # **NEW: For Aligned Rank Transform ANOVA**
library(moments)  # For skewness() and kurtosis()

# Read the CSV file
gaze_data <- read.csv("C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/data/gaze_data.csv",
                    stringsAsFactors = FALSE)

colnames(gaze_data) <- c(
  "participant_id",
  "condition",
  "version",
  "snippet_id",
  "fixation_duration",
  "fixation_count",
  "saccade_length",
  "pupil_dilation"
)

# --- Convert to Factors ---
gaze_data <- gaze_data %>%
  mutate(
    participant_id = as.factor(participant_id),
    condition = as.factor(condition),
    version = as.factor(version)
  )

# --- List of Metrics to Analyze ---
metrics <- c("fixation_duration", "fixation_count", "saccade_length", "pupil_dilation")

# --- Check for Missing Data (Original Check Retained) ---
cat("=== Missing Data Check ===\n")
missing_summary <- gaze_data %>%
  pivot_longer(cols = all_of(metrics), names_to = "metric", values_to = "value") %>%
  group_by(metric, participant_id, condition, version) %>%
  summarise(missing = all(is.na(value)), .groups = "drop") %>%
  filter(missing == TRUE)

if (nrow(missing_summary) > 0) {
  print(missing_summary)
  cat("\nWARNING: Missing data detected. ART-ANOVA will perform listwise deletion on the ROWS that contain NA for the analyzed metric.\n")
} else {
  cat("No missing data per participant × condition × version. (Balanced Design)\n")
}

# Get total number of unique participants before any filtering
total_participants <- length(unique(gaze_data$participant_id))

# --- Analyze Each Metric Separately ---
for (metric in metrics) {
  
  cat("\n======================================\n")
  cat("Analyzing:", metric, " (via ART-ANOVA)\n")
  cat("======================================\n")
  
  # Filter only rows where this metric is not missing (Row-wise deletion)
  metric_data <- gaze_data %>%
    filter(!is.na(!!sym(metric))) %>%
    select(participant_id, condition, version, all_of(metric))
  
  rows_before <- nrow(gaze_data)
  rows_after <- nrow(metric_data)
  unique_participants <- length(unique(metric_data$participant_id))
  
  # --- LOGGING ---
  cat("Total participants in original dataset:", total_participants, "\n")
  cat("**Valid participants for", metric, ":", unique_participants, "**\n") 
  
  if (unique_participants < total_participants) {
    participants_lost <- total_participants - unique_participants
    cat(paste0("NOTE: ", participants_lost, " participant(s) were **entirely lost** for ", metric, " analysis (no valid data remaining).\n"))
  }
  
  cat(paste0(
    "Rows in original dataset: ", rows_before, "\n",
    "Rows retained for analysis: ", rows_after, "\n",
    "Rows eliminated due to missing ", metric, " (row-wise deletion): ", rows_before - rows_after, "\n"
  ))
  
  # ======================================
  # *** PRE-ANALYSIS CHECKS (Context) ***
  # ======================================
  cat("\n--- PRE-ANALYSIS CHECKS (for Visualization/Context) ---\n")
  
  # 1. Outlier Check 
  outlier_check <- metric_data %>%
    group_by(condition, version) %>%
    identify_outliers(!!sym(metric)) 
  
  if (nrow(outlier_check) > 0) {
    cat(paste0("WARNING: ", nrow(outlier_check), " potential outliers identified across conditions.\n"))
  } else {
    cat("No extreme outliers detected.\n")
  }
  
  # 2. Visualize Distributions 
  p_dist <- ggplot(metric_data, aes(x = interaction(condition, version), y = !!sym(metric))) +
    geom_boxplot() +
    labs(title = paste("Distribution of", metric), x = "Condition * Version Cell", y = metric) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  plot_filename <- paste0("distribution_", metric, ".png")
  ggsave(plot_filename, plot = p_dist, width = 6, height = 4)
  cat(paste0("Distribution plot saved as: ", plot_filename, "\n"))
  
  # 3. Normality Check 
  normality_test <- metric_data %>%
    group_by(condition, version) %>%
    shapiro_test(!!sym(metric)) %>%
    filter(p < 0.05) 
  
  if (nrow(normality_test) > 0) {
    cat("\nWARNING: Normality violated (p < 0.05) in the following cells (**ART is appropriate**):\n")
    print(normality_test)
  } else {
    cat("\nNormality seems adequate in all cells.\n")
  }
  
  # ======================================
  # *** Aligned Rank Transform (ART) ***
  # ======================================
  
  cat("\n--- RUNNING ART-ANOVA ---\n")
  
  # Construct the formula string dynamically: DV ~ WITHIN_FACTORS + (1 | SUBJECT_ID)
  dv_name <- metric
  # Note the formula structure for repeated measures: (1 | participant_id)
  formula_str <- paste(dv_name, "~ condition * version + (1 | participant_id)")
  formula_sym <- as.formula(formula_str)
  
  # Perform the Aligned Rank Transform
  art_model <- tryCatch({
    art(formula_sym, data = metric_data)
  }, error = function(e) {
    cat("ERROR running art():", conditionMessage(e), "\n")
    return(NULL)
  })
  
  if (!is.null(art_model)) {
    
    # **FIXED: Use generic anova() which calls the correct method for the ART model**
    cat("\n--- ART-ANOVA Table ---\n")
    art_result <- anova(art_model) 
    print(art_result)
    
    # ======================================
    # *** Post-hoc Comparisons (art.con) ***
    # ======================================
    
    # Identify the interaction p-value from the ANOVA table
    interaction_row <- art_result[grepl("condition:version", rownames(art_result)), ]
    
    # Safely extract the p-value
    interaction_p <- if (nrow(interaction_row) == 1 && "Pr(>F)" %in% colnames(interaction_row)) {
      interaction_row[["Pr(>F)"]]
    } else {
      1 # Assume non-significant if p-value extraction fails
    }
    
    # Use art.con() for reliable post-hoc testing
    if (interaction_p > 0.05) {
      cat("\n(Interaction not significant, running main effects post-hoc via art.con)\n")
      
      # Post-hoc for Condition
      cat("\n--- Post-hoc for Main Effect: Condition ---\n")
      # Use Tukey adjustment for multiple comparisons
      cond_posthoc <- art.con(art_model, "condition", adjust = "Tukey")
      print(summary(cond_posthoc))
      
      # Post-hoc for Version
      cat("\n--- Post-hoc for Main Effect: Version ---\n")
      vers_posthoc <- art.con(art_model, "version", adjust = "Tukey")
      print(summary(vers_posthoc))
      
    } else {
      # Print the interaction post-hoc if significant
      cat("\n--- Post-hoc for Significant Interaction: condition * version ---\n")
      interaction_posthoc <- art.con(art_model, "condition:version", adjust = "Tukey")
      print(summary(interaction_posthoc))
    }
    
    # --- Interaction Plot (Retained) ---
    interaction_plot <- ggplot(metric_data, aes(x = version, y = !!sym(metric), fill = condition)) +
      stat_summary(fun = mean, geom = "bar", position = "dodge", alpha = 0.8) +
      stat_summary(fun.data = mean_se, geom = "errorbar", 
                   position = position_dodge(0.9), width = 0.2) + 
      labs(
        title = paste("Interaction: ", metric),
        y = metric,
        x = "Version"
      ) +
      theme_minimal()
    
    # Save the plot
    plot_filename <- paste0("interaction_ART_", metric, ".png")
    ggsave(plot_filename, plot = interaction_plot, width = 6, height = 4)
    cat(paste0("Interaction plot saved as: ", plot_filename, "\n"))
  }
}


# ==== REVISED ANALYSIS: Add Snippet as Random Effect (Addresses Reviewer Comment 9) ====

cat("\n\n======================================\n")
cat("SENSITIVITY CHECK: Re-running ART-ANOVA with Snippet as Random Effect\n")
cat("======================================\n")

# Ensure snippet_id exists and is a factor
if (!"snippet_id" %in% colnames(gaze_data)) {
  stop("Column 'snippet_id' not found. Please add it based on your counterbalancing table (Table 2).")
}
gaze_data$snippet_id <- as.factor(gaze_data$snippet_id)

for (metric in metrics) {
  
  cat("\n======================================\n")
  cat("Sensitivity Check:", metric, "(with Snippet as Random Effect)\n")
  cat("======================================\n")
  
  # Filter only rows where this metric is not missing
  metric_data_snippet <- gaze_data %>%
    filter(!is.na(!!sym(metric))) %>%
    select(participant_id, condition, version, snippet_id, all_of(metric))
  
  # --- Fit ART model WITH snippet as random intercept ---
  formula_snippet <- as.formula(
    paste(metric, "~ condition * version + (1 | participant_id) + (1 | snippet_id)")
  )
  
  art_model_snippet <- tryCatch({
    art(formula_snippet, data = metric_data_snippet)
  }, error = function(e) {
    cat("ERROR running art() with snippet random effect for", metric, ":", 
        conditionMessage(e), "\n")
    return(NULL)
  })
  
  if (!is.null(art_model_snippet)) {
    
    # ANOVA table from revised model
    cat("\n--- ART-ANOVA WITH Snippet Random Effect ---\n")
    anova_snippet <- anova(art_model_snippet)
    print(anova_snippet)
    
    # --- Fit original model WITHOUT snippet for direct comparison ---
    formula_no_snippet <- as.formula(
      paste(metric, "~ condition * version + (1 | participant_id)")
    )
    
    art_model_no_snippet <- tryCatch({
      art(formula_no_snippet, data = metric_data_snippet)
    }, error = function(e) {
      cat("ERROR running art() without snippet random effect for", metric, ":", 
          conditionMessage(e), "\n")
      return(NULL)
    })
    
    if (!is.null(art_model_no_snippet)) {
      cat("\n--- ART-ANOVA WITHOUT Snippet Random Effect (Original Model) ---\n")
      anova_no_snippet <- anova(art_model_no_snippet)
      print(anova_no_snippet)
      
      # Extract key F-values for comparison
      cat("\n--- Comparison Summary for", metric, "---\n")
      cat("Effect         | F (without snippet) | F (with snippet)\n")
      cat("--------------------------------------------------------\n")
      
      for (effect_name in rownames(anova_snippet)) {
        f_with    <- round(anova_snippet[effect_name, "F"], 3)
        p_with    <- round(anova_snippet[effect_name, "Pr(>F)"], 4)
        
        if (effect_name %in% rownames(anova_no_snippet)) {
          f_without <- round(anova_no_snippet[effect_name, "F"], 3)
          p_without <- round(anova_no_snippet[effect_name, "Pr(>F)"], 4)
          cat(sprintf("%-20s | F=%-8s p=%-8s | F=%-8s p=%-8s\n",
                      effect_name, f_without, p_without, f_with, p_with))
        }
      }
    }
    
    # --- Post-hoc on revised model for version main effect ---
    # (version is the key significant effect in gaze metrics)
    cat("\n--- Post-hoc: Version Main Effect (Snippet-Controlled) ---\n")
    vers_posthoc_snippet <- tryCatch({
      art.con(art_model_snippet, "version", adjust = "bonferroni")
    }, error = function(e) {
      cat("Post-hoc error for version:", conditionMessage(e), "\n")
      return(NULL)
    })
    if (!is.null(vers_posthoc_snippet)) print(summary(vers_posthoc_snippet))
    
    # --- Post-hoc on interaction if significant ---
    interaction_p_snippet <- anova_snippet[
      grepl("condition:version", rownames(anova_snippet)), "Pr(>F)"
    ]
    
    if (length(interaction_p_snippet) > 0 && interaction_p_snippet < 0.05) {
      cat("\n--- Post-hoc: Significant Interaction (Snippet-Controlled) ---\n")
      inter_posthoc_snippet <- tryCatch({
        art.con(art_model_snippet, "condition:version", adjust = "bonferroni")
      }, error = function(e) {
        cat("Post-hoc error for interaction:", conditionMessage(e), "\n")
        return(NULL)
      })
      if (!is.null(inter_posthoc_snippet)) print(summary(inter_posthoc_snippet))
    }
  }
}




# ======================================
# COMPREHENSIVE DISTRIBUTION + THRESHOLD
# SENSITIVITY ANALYSIS
# FILTERED: Condition 2 × Messy Version Only
# ======================================

# =========================================================
# REQUIRED:
 threshold_list <- c(
   fixation_duration = 241.31,
   fixation_count    = 2.89,
   saccade_length    = 132.74,
   pupil_dilation    = 0.1
 )
# =========================================================

cat("\n\n======================================\n")
cat("COMPREHENSIVE DISTRIBUTION + SENSITIVITY ANALYSIS\n")
cat("Subset: Condition 2 | Version: Messy\n")
cat("======================================\n")

for (metric in metrics) {
  
  cat("\n======================================\n")
  cat("Distribution Analysis:", metric, "\n")
  cat("Subset: Condition 2 × Messy\n")
  cat("======================================\n")
  
  # ------------------------------------------------
  # FILTER DATA
  # ------------------------------------------------
  
  metric_data <- gaze_data %>%
    filter(
      !is.na(!!sym(metric)),
      condition == "2",
      version   == "messy"
    ) %>%
    select(participant_id, condition, version, all_of(metric))
  
  values <- metric_data[[metric]]
  
  cat(sprintf("Rows in subset: %d | Participants: %d\n",
              nrow(metric_data),
              length(unique(metric_data$participant_id))))
  
  # ------------------------------------------------
  # ORIGINAL FIXED THRESHOLD
  # ------------------------------------------------
  
  original_threshold <- threshold_list[[metric]]
  
  if (is.null(original_threshold)) {
    stop(paste("Missing threshold for metric:", metric))
  }
  
  cat("\n--------------------------------------\n")
  cat("ORIGINAL FIXED THRESHOLD\n")
  cat("--------------------------------------\n")
  cat(sprintf("Threshold = %.4f\n", original_threshold))
  
  # ------------------------------------------------
  # DESCRIPTIVE STATISTICS
  # ------------------------------------------------
  
  cat("\n--- Descriptive Statistics ---\n")
  
  overall_stats <- metric_data %>%
    summarise(
      n           = n(),
      mean        = mean(!!sym(metric)),
      median      = median(!!sym(metric)),
      sd          = sd(!!sym(metric)),
      se          = sd / sqrt(n),
      variance    = var(!!sym(metric)),
      min         = min(!!sym(metric)),
      max         = max(!!sym(metric)),
      range       = max - min,
      q1          = quantile(!!sym(metric), 0.25),
      q3          = quantile(!!sym(metric), 0.75),
      iqr         = IQR(!!sym(metric)),
      p10         = quantile(!!sym(metric), 0.10),
      p90         = quantile(!!sym(metric), 0.90),
      skewness    = moments::skewness(!!sym(metric)),
      kurtosis    = moments::kurtosis(!!sym(metric)),
      cv_percent  = (sd / mean) * 100,
      ci_lower_95 = mean - 1.96 * se,
      ci_upper_95 = mean + 1.96 * se
    )
  
  print(as.data.frame(overall_stats))
  
  # ------------------------------------------------
  # THRESHOLD POSITION ANALYSIS
  # ------------------------------------------------
  
  cat("\n--- Threshold Position Analysis ---\n")
  
  metric_mean <- mean(values)
  metric_sd   <- sd(values)
  
  threshold_z <- (original_threshold - metric_mean) / metric_sd
  
  threshold_percentile <- ecdf(values)(original_threshold)
  
  cat(sprintf("Threshold z-score: %.3f\n", threshold_z))
  cat(sprintf("Threshold percentile: %.1f%%\n",
              threshold_percentile * 100))
  
  # INTERPRETATION
  
  if (abs(threshold_z) < 0.5) {
    cat("Interpretation: Threshold near center -> HIGH sensitivity expected\n")
  } else if (abs(threshold_z) < 1) {
    cat("Interpretation: Threshold moderately central -> MODERATE sensitivity expected\n")
  } else {
    cat("Interpretation: Threshold far from center -> LOWER sensitivity expected\n")
  }
  
  # ------------------------------------------------
  # NORMALITY TEST
  # ------------------------------------------------
  
  cat("\n--- Normality Test ---\n")
  
  sw <- shapiro.test(values)
  
  cat(sprintf(
    "Shapiro-Wilk: W = %.4f, p = %.6f — Normal (p>=0.05)? %s\n",
    sw$statistic,
    sw$p.value,
    ifelse(sw$p.value >= 0.05, "YES", "NO")
  ))
  
  # ------------------------------------------------
  # OUTLIER SUMMARY
  # ------------------------------------------------
  
  cat("\n--- Outlier Summary ---\n")
  
  outlier_full <- metric_data %>%
    identify_outliers(!!sym(metric))
  
  if (nrow(outlier_full) > 0) {
    
    cat(sprintf(
      "Total outliers: %d | Extreme outliers: %d\n",
      nrow(outlier_full),
      sum(outlier_full$is.extreme)
    ))
    
    print(as.data.frame(outlier_full))
    
  } else {
    
    cat("No outliers detected.\n")
  }
  
  # =========================================================
  # THRESHOLD SENSITIVITY ANALYSIS
  # =========================================================
  
  cat("\n======================================\n")
  cat("THRESHOLD SENSITIVITY ANALYSIS\n")
  cat("======================================\n")
  
  # ------------------------------------------------
  # DEFINE DISTRIBUTION-INFORMED THRESHOLDS
  # ------------------------------------------------
  
  threshold_set <- tibble(
    threshold_name = c(
      "minus_20_percent",
      "original",
      "plus_20_percent",
      "q1",
      "median",
      "q3",
      "mean_minus_half_sd",
      "mean_plus_half_sd"
    ),
    
    threshold_value = c(
      original_threshold * 0.80,
      original_threshold,
      original_threshold * 1.20,
      quantile(values, 0.25),
      median(values),
      quantile(values, 0.75),
      mean(values) - 0.5 * sd(values),
      mean(values) + 0.5 * sd(values)
    )
  )
  
  print(threshold_set)
  
  # ------------------------------------------------
  # CLASSIFICATION FUNCTION
  # ------------------------------------------------
  
  classify_metric <- function(x, threshold) {
    ifelse(x >= threshold, "HIGH", "LOW")
  }
  
  # ------------------------------------------------
  # BASELINE CLASSIFICATION
  # ------------------------------------------------
  
  baseline_class <- classify_metric(values, original_threshold)
  
  # =========================================================
  # PERCENTAGE-BASED THRESHOLD PERTURBATION ANALYSIS
  # =========================================================
  
  cat("\n======================================\n")
  cat("PERCENTAGE THRESHOLD PERTURBATION\n")
  cat("======================================\n")
  
  # ------------------------------------------------
  # DEFINE PERCENTAGE SHIFTS
  # ------------------------------------------------
  
  percentage_shifts <- c(
    -20,
    -15,
    -10,
    -5,
    0,
    5,
    10,
    15,
    20
  )
  
  perturbation_results <- list()
  
  # ------------------------------------------------
  # LOOP THROUGH PERCENTAGE SHIFTS
  # ------------------------------------------------
  
  for (j in seq_along(percentage_shifts)) {
    
    shift_percent <- percentage_shifts[j]
    
    # new perturbed threshold
    
    perturbed_threshold <-
      original_threshold * (1 + shift_percent / 100)
    
    # classify using perturbed threshold
    
    perturbed_class <-
      classify_metric(values, perturbed_threshold)
    
    # compare to original classification
    
    agreement_percent <-
      mean(perturbed_class == baseline_class) * 100
    
    changed_classifications <-
      sum(perturbed_class != baseline_class)
    
    # transition directions
    
    low_to_high <- sum(
      baseline_class == "LOW" &
        perturbed_class == "HIGH"
    )
    
    high_to_low <- sum(
      baseline_class == "HIGH" &
        perturbed_class == "LOW"
    )
    
    # counts
    
    high_count <- sum(perturbed_class == "HIGH")
    low_count  <- sum(perturbed_class == "LOW")
    
    # save results
    
    perturbation_results[[j]] <- tibble(
      metric                  = metric,
      shift_percent           = shift_percent,
      perturbed_threshold     = perturbed_threshold,
      agreement_percent       = agreement_percent,
      changed_classifications = changed_classifications,
      low_to_high             = low_to_high,
      high_to_low             = high_to_low,
      high_count              = high_count,
      low_count               = low_count
    )
  }
  
  # ------------------------------------------------
  # COMBINE RESULTS
  # ------------------------------------------------
  
  perturbation_df <- bind_rows(perturbation_results)
  
  cat("\n--- Percentage Perturbation Results ---\n")
  print(perturbation_df)
  
  # ------------------------------------------------
  
  # INTERPRETATION SUMMARY
  
  # ------------------------------------------------
  
  cat("\n--- Interpretation Summary ---\n")
  
  # Use ONLY perturbation results
  
  # (reviewer specifically asked for ±20% sensitivity)
  
  # Most stable perturbations
  
  most_stable <- perturbation_df %>%
    dplyr::arrange(
      desc(agreement_percent),
      changed_classifications
    )
  
  cat("\nMost stable perturbation thresholds:\n")
  
  print(
    head(
      most_stable %>%
        dplyr::select(
          shift_percent,
          perturbed_threshold,
          agreement_percent,
          changed_classifications
        ),
      3
    )
  )
  
  # Most disruptive perturbations
  
  most_sensitive <- perturbation_df %>%
    dplyr::arrange(
      desc(changed_classifications),
      agreement_percent
    )
  
  cat("\nMost disruptive perturbation thresholds:\n")
  
  print(
    head(
      most_sensitive %>%
        dplyr::select(
          shift_percent,
          perturbed_threshold,
          agreement_percent,
          changed_classifications
        ),
      3
    )
  )
  
  # ------------------------------------------------
  
  # ROBUSTNESS INTERPRETATION
  
  # ------------------------------------------------
  
  max_change <- max(
    perturbation_df$changed_classifications
  )
  
  max_change_pct <- round(
    max_change / nrow(metric_data) * 100,
    1
  )
  
  min_agreement <- round(
    min(perturbation_df$agreement_percent),
    1
  )
  
  cat("\nOverall robustness interpretation:\n")
  
  if (min_agreement >= 90) {
    
    cat(
      sprintf(
        "VERY ROBUST: Minimum agreement across perturbations = %.1f%%\n",
        min_agreement
      )
    )
    
  } else if (min_agreement >= 75) {
    
    cat(
      sprintf(
        "MODERATELY ROBUST: Minimum agreement across perturbations = %.1f%%\n",
        min_agreement
      )
    )
    
  } else {
    
    cat(
      sprintf(
        "HIGHLY SENSITIVE: Minimum agreement across perturbations = %.1f%%\n",
        min_agreement
      )
    )
    
  }
  
  cat(
    sprintf(
      "Maximum classification change = %.1f%% of participants\n",
      max_change_pct
    )
  )
  
  # ------------------------------------------------
  # PARTICIPANT-LEVEL STABILITY
  # ------------------------------------------------
  
  cat("\n--- Participant-Level Threshold Stability ---\n")
  
  participant_perturbation <- metric_data %>%
    mutate(
      baseline_class = baseline_class
    )
  
  for (j in seq_along(percentage_shifts)) {
    
    shift_percent <- percentage_shifts[j]
    
    perturbed_threshold <-
      original_threshold * (1 + shift_percent / 100)
    
    col_name <- paste0(
      ifelse(shift_percent >= 0, "plus_", "minus_"),
      abs(shift_percent),
      "_percent"
    )
    
    participant_perturbation[[col_name]] <-
      classify_metric(values, perturbed_threshold)
  }
  
  participant_perturbation <- participant_perturbation %>%
    rowwise() %>%
    mutate(
      perturbation_changes =
        sum(
          c_across(
            minus_20_percent:plus_20_percent
          ) != baseline_class
        )
    ) %>%
    ungroup()
  
  print(
    participant_perturbation %>%
      select(
        participant_id,
        all_of(metric),
        baseline_class,
        perturbation_changes
      ) %>%
      arrange(desc(perturbation_changes))
  )
  
  # ------------------------------------------------
  # VISUALIZATION: PERCENTAGE SENSITIVITY
  # ------------------------------------------------
  
  p_sensitivity <- ggplot(
    perturbation_df,
    aes(
      x = shift_percent,
      y = changed_classifications
    )
  ) +
    
    geom_line(linewidth = 1) +
    
    geom_point(size = 3) +
    
    labs(
      title = paste(
        "Threshold Perturbation Sensitivity —",
        metric
      ),
      
      subtitle =
        "Number of participants changing HIGH/LOW classification",
      
      x = "Threshold Change (%)",
      y = "Changed Classifications"
    ) +
    
    theme_minimal()
  
  ggsave(
    paste0(
      "threshold_perturbation_",
      metric,
      ".png"
    ),
    p_sensitivity,
    width = 7,
    height = 4
  )
  
  cat("\nSaved plot:\n")
  
  cat(
    paste0(
      "  threshold_perturbation_",
      metric,
      ".png\n"
    )
  )
  
  # ------------------------------------------------
  # SENSITIVITY COMPARISON
  # ------------------------------------------------
  
  sensitivity_results <- list()
  
  for (i in 1:nrow(threshold_set)) {
    
    current_name  <- threshold_set$threshold_name[i]
    current_thr   <- threshold_set$threshold_value[i]
    
    current_class <- classify_metric(values, current_thr)
    
    # agreement with original threshold
    
    agreement <- mean(current_class == baseline_class)
    
    # flip directions
    
    low_to_high <- sum(
      baseline_class == "LOW" &
        current_class  == "HIGH"
    )
    
    high_to_low <- sum(
      baseline_class == "HIGH" &
        current_class  == "LOW"
    )
    
    total_changed <- sum(current_class != baseline_class)
    
    sensitivity_results[[i]] <- tibble(
      metric                = metric,
      threshold_name        = current_name,
      threshold_value       = current_thr,
      agreement_percent     = agreement * 100,
      changed_classifications = total_changed,
      low_to_high           = low_to_high,
      high_to_low           = high_to_low,
      high_count            = sum(current_class == "HIGH"),
      low_count             = sum(current_class == "LOW")
    )
  }
  
  sensitivity_df <- bind_rows(sensitivity_results)
  
  cat("\n--- Sensitivity Results ---\n")
  print(sensitivity_df)
  
  # ------------------------------------------------
  # MOST UNSTABLE PARTICIPANTS
  # ------------------------------------------------
  
  cat("\n--- Participant Classification Stability ---\n")
  
  participant_stability <- metric_data %>%
    mutate(
      baseline = baseline_class
    )
  
  for (i in 1:nrow(threshold_set)) {
    
    current_name <- threshold_set$threshold_name[i]
    current_thr  <- threshold_set$threshold_value[i]
    
    participant_stability[[current_name]] <-
      classify_metric(values, current_thr)
  }
  
  participant_stability <- participant_stability %>%
    rowwise() %>%
    mutate(
      classification_changes =
        sum(c_across(
          minus_20_percent:mean_plus_half_sd
        ) != baseline)
    ) %>%
    ungroup()
  
  print(
    participant_stability %>%
      select(
        participant_id,
        all_of(metric),
        baseline,
        classification_changes
      ) %>%
      arrange(desc(classification_changes))
  )
  
  # =========================================================
  # VISUALIZATION SUITE
  # =========================================================
  
  # ------------------------------------------------
  # HISTOGRAM + THRESHOLDS
  # ------------------------------------------------
  
  p_hist <- ggplot(metric_data, aes(x = !!sym(metric))) +
    
    geom_histogram(
      aes(y = after_stat(density)),
      bins = 30,
      fill = "steelblue",
      colour = "white",
      alpha = 0.8
    ) +
    
    geom_density(
      colour = "firebrick",
      linewidth = 1
    ) +
    
    geom_vline(
      xintercept = original_threshold,
      colour = "black",
      linewidth = 1.2
    ) +
    
    geom_vline(
      xintercept = original_threshold * 0.80,
      colour = "darkorange",
      linetype = "dashed",
      linewidth = 1
    ) +
    
    geom_vline(
      xintercept = original_threshold * 1.20,
      colour = "darkgreen",
      linetype = "dashed",
      linewidth = 1
    ) +
    
    geom_vline(
      xintercept = median(values),
      colour = "purple",
      linetype = "dotted",
      linewidth = 1
    ) +
    
    labs(
      title = paste(
        "Distribution + Threshold Sensitivity —",
        metric
      ),
      
      subtitle =
        "Black = Original | Orange = -20% | Green = +20% | Purple = Median",
      
      x = metric,
      y = "Density"
    ) +
    
    theme_minimal()
  
  ggsave(
    paste0("hist_sensitivity_", metric, ".png"),
    p_hist,
    width = 8,
    height = 5
  )
  
  # ------------------------------------------------
  # BOXPLOT
  # ------------------------------------------------
  
  p_box <- ggplot(
    metric_data,
    aes(
      x = interaction(condition, version),
      y = !!sym(metric)
    )
  ) +
    
    geom_boxplot(
      fill = "steelblue",
      alpha = 0.5,
      outlier.shape = NA
    ) +
    
    geom_jitter(
      width = 0.08,
      alpha = 0.5,
      size = 2,
      colour = "steelblue4"
    ) +
    
    geom_hline(
      yintercept = original_threshold,
      colour = "black",
      linewidth = 1
    ) +
    
    geom_hline(
      yintercept = original_threshold * 0.80,
      colour = "darkorange",
      linetype = "dashed"
    ) +
    
    geom_hline(
      yintercept = original_threshold * 1.20,
      colour = "darkgreen",
      linetype = "dashed"
    ) +
    
    labs(
      title = paste(
        "Threshold Placement —",
        metric
      ),
      
      subtitle =
        "Black = Original | Orange = -20% | Green = +20%",
      
      x = "Condition × Version",
      y = metric
    ) +
    
    theme_minimal()
  
  ggsave(
    paste0("box_sensitivity_", metric, ".png"),
    p_box,
    width = 6,
    height = 5
  )
  
  # ------------------------------------------------
  # FINAL SUMMARY
  # ------------------------------------------------
  
  cat("\nPlots saved:\n")
  
  cat(
    paste0(
      "  hist_sensitivity_", metric, ".png\n",
      "  box_sensitivity_",  metric, ".png\n"
    )
  )
}
