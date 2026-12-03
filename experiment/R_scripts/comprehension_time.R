# ================================================================
# GazeCopilot – Comprehension Time Analysis
# Linear Mixed-Effects Model (LMM)
#
# Model: log(time) ~ condition * version
#                  + snippet_id          # fixed effect
#                  + (1 | participant_id) # random effect
#
# Reviewer C9 Response:
#   Snippet difficulty is controlled for via a FIXED effect.
#
#   Rationale for fixed rather than random:
#   With only 3 snippets, a random intercept for snippet_id
#   estimates its variance from a single degree of freedom,
#   which is unreliable (Gelman & Hill, 2007; Barr et al., 2013).
#   A fixed effect uses 2 df to estimate snippet differences
#   directly and transparently, which is the standard
#   recommendation when the number of grouping levels is small.
#   The 3 snippets are also deliberately constructed experimental
#   stimuli, not a random sample from a population of snippets,
#   which further supports treating them as fixed.
#
#   Precedent: Karac et al. (IEEE TSE, 2021) faced an identical
#   design — a within-subjects crossover experiment with only
#   2 experimental tasks — and treated the task as a fixed effect
#   with participant as the sole random effect:
#     sqrt(CORRECTNESS) ~ TASK_GRA + TASK + (1 | PARTICIPANT)
#   We follow this established approach directly.
#
#   References:
#   - Karac, Turhan & Juristo (2021). A Controlled Experiment
#     with Novice Developers on the Impact of Task Description
#     Granularity on Software Quality in TDD. IEEE TSE, 47(7).
#   - Gelman & Hill (2007). Data Analysis Using Regression and
#     Multilevel/Hierarchical Models. Cambridge University Press.
#   - Barr et al. (2013). Random effects structure for
#     confirmatory hypothesis testing. Journal of Memory
#     and Language, 68(3), 255-278.
# ================================================================


# ================================================================
# 0. PACKAGES
# ================================================================

required_packages <- c(
  "dplyr", "ggplot2", "patchwork",
  "lme4", "lmerTest", "emmeans",
  "performance", "car", "lubridate"
)

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}


# ================================================================
# 1. LOAD & CLEAN DATA
# ================================================================

OUT_DIR <- "C:/Users/2956717E/OneDrive - University of Glasgow/Desktop/TOSEM Submission/GazeCopilot_Replication_Package/experiment/"

dataset <- read.csv(
  file.path(OUT_DIR, "data/comprehension_time.csv"),
  stringsAsFactors = FALSE
)

dataset <- dataset %>%
  filter(
    !is.na(comprehension_time),
    grepl("^\\d{1,2}:\\d{2}(\\.\\d+)?$", comprehension_time)
  ) %>%
  mutate(
    comprehension_minutes = period_to_seconds(ms(comprehension_time)) / 60,
    log_time              = log(comprehension_minutes),
    condition             = relevel(factor(condition), ref = "1"),
    version               = factor(version, levels = c("messy", "refactored")),
    participant_id        = factor(participant_id),
    snippet_id            = factor(snippet_id)
  )

cat("Rows:", nrow(dataset),
    "| Participants:", nlevels(dataset$participant_id),
    "| Snippets:", nlevels(dataset$snippet_id), "\n\n")


# ================================================================
# 2. DESCRIPTIVE STATISTICS
# ================================================================

desc_stats <- dataset %>%
  group_by(condition, version) %>%
  summarise(
    n      = n(),
    Mean   = round(mean(comprehension_minutes), 2),
    Median = round(median(comprehension_minutes), 2),
    SD     = round(sd(comprehension_minutes), 2),
    Min    = round(min(comprehension_minutes), 2),
    Max    = round(max(comprehension_minutes), 2),
    .groups = "drop"
  )

cat("=== Descriptive Statistics ===\n")
print(desc_stats)


# ================================================================
# 3. ASSUMPTION CHECKS BEFORE MODELLING
# ================================================================

cat("\n=== PRE-MODELLING ASSUMPTION CHECKS ===\n\n")

# ------------------------------------------------
# A. Skewness: does log-transform help?
# ------------------------------------------------

skew <- function(x) mean((x - mean(x))^3) / sd(x)^3

cat("A. Skewness\n")
cat("  Raw skewness      :", round(skew(dataset$comprehension_minutes), 3), "\n")
cat("  Log skewness      :", round(skew(dataset$log_time), 3), "\n")
cat("  -> Values near 0 indicate approximate symmetry.\n\n")

# ------------------------------------------------
# B. Univariate normality of log_time (Shapiro-Wilk)
#    Note: SW is sensitive with large N; treat as a guide only.
# ------------------------------------------------

cat("B. Shapiro-Wilk on log_time\n")
sw <- shapiro.test(dataset$log_time)
cat("  W =", round(sw$statistic, 4),
    "| p =", round(sw$p.value, 4), "\n")
cat("  -> p > .05 supports normality assumption.\n\n")

# ------------------------------------------------
# C. Outliers: Z-scores on log_time
# ------------------------------------------------

cat("C. Outlier Check (|z| > 3)\n")
dataset$z_log_time <- scale(dataset$log_time)[, 1]
outliers <- dataset %>% filter(abs(z_log_time) > 3)
cat("  Outliers detected:", nrow(outliers), "\n")
if (nrow(outliers) > 0) print(outliers %>% select(participant_id, snippet_id, condition, version, comprehension_minutes))
cat("\n")

# ------------------------------------------------
# D. Visual checks: histograms + QQ plot
# ------------------------------------------------

p_raw <- ggplot(dataset, aes(x = comprehension_minutes)) +
  geom_histogram(bins = 20, color = "black", fill = "steelblue") +
  theme_minimal() +
  labs(title = "A. Raw Comprehension Time", x = "Minutes", y = "Count")

p_log <- ggplot(dataset, aes(x = log_time)) +
  geom_histogram(bins = 20, color = "black", fill = "steelblue") +
  theme_minimal() +
  labs(title = "B. Log-Transformed Time", x = "log(Minutes)", y = "Count")

p_qq <- ggplot(dataset, aes(sample = log_time)) +
  stat_qq() + stat_qq_line() +
  theme_minimal() +
  labs(title = "C. QQ Plot of log_time")

p_violin <- ggplot(dataset, aes(x = interaction(condition, version),
                                y = comprehension_minutes,
                                fill = condition)) +
  geom_violin(trim = FALSE, alpha = 0.5) +
  geom_boxplot(width = 0.1) +
  theme_minimal() +
  labs(title = "D. Time by Condition × Version",
       x = "Condition × Version", y = "Minutes")

pre_plot <- (p_raw | p_log) / (p_qq | p_violin)
print(pre_plot)
ggsave(file.path(OUT_DIR, "pre_model_assumption_checks.png"),
       pre_plot, width = 10, height = 7)

cat("Pre-model diagnostic plots saved.\n\n")


# ================================================================
# 4. FIT MODELS
# ================================================================

# Primary model: snippet as fixed effect, participant as random
# Snippet is fixed because only 3 levels exist — too few to
# reliably estimate a random-effect variance (needs ~5-6 minimum).
lmm_full <- lmer(
  log_time ~ condition * version + snippet_id +
    (1 | participant_id),
  data = dataset,
  REML = FALSE
)

# Reduced model: no snippet control (for LRT)
lmm_reduced <- lmer(
  log_time ~ condition * version +
    (1 | participant_id),
  data = dataset,
  REML = FALSE
)


# ================================================================
# 5. JUSTIFY SNIPPET FIXED EFFECT (LRT)
# ================================================================

# A significant LRT confirms that controlling for snippet
# difficulty improves model fit, validating the reviewer's concern
# and our decision to include snippet_id as a covariate.
#
# This approach directly mirrors Karac et al. (IEEE TSE, 2021),
# who included TASK as a fixed effect (not random) in an
# identically structured within-subjects crossover experiment
# with only 2 experimental objects:
#   sqrt(CORRECTNESS) ~ TASK_GRA + TASK + (1 | PARTICIPANT)

cat("=== Likelihood Ratio Test: snippet fixed effect ===\n")
cat("(Confirms snippet difficulty warrants control)\n\n")
lrt <- anova(lmm_reduced, lmm_full)
print(lrt)
cat("-> If p < .05, controlling for snippet significantly improves fit.\n\n")

cat("--- Snippet Fixed Effect Coefficients ---\n")
cat("(Shows direction and magnitude of each snippet's difficulty offset)\n")
print(summary(lmm_full)$coefficients[
  grep("snippet_id", rownames(summary(lmm_full)$coefficients)), ,
  drop = FALSE
])
cat("\n")


# ================================================================
# 6. FIXED EFFECTS
# ================================================================

cat("=== Fixed Effects (Type III) ===\n")
print(anova(lmm_full, type = 3))


# ================================================================
# 7. MODEL FIT
# ================================================================

cat("\n=== Model Fit ===\n")
cat("AIC:", round(AIC(lmm_full), 2),
    "| BIC:", round(BIC(lmm_full), 2),
    "| LogLik:", round(as.numeric(logLik(lmm_full)), 2), "\n")

cat("\n--- R-squared ---\n")
cat("Marginal R2 = variance explained by fixed effects (condition, version, snippet).\n")
cat("Conditional R2 = fixed + participant random effect.\n")
print(performance::r2(lmm_full))

cat("\n--- ICC (participant) ---\n")
cat("Proportion of variance attributable to between-participant differences.\n")
print(performance::icc(lmm_full))


# ================================================================
# 8. POST-HOC ASSUMPTION CHECKS (on model residuals)
# ================================================================

cat("\n=== POST-MODELLING ASSUMPTION CHECKS ===\n\n")

res <- residuals(lmm_full)
fit <- fitted(lmm_full)

# ------------------------------------------------
# A. Normality of residuals (Shapiro-Wilk)
# ------------------------------------------------

cat("A. Shapiro-Wilk on model residuals\n")
sw_res <- shapiro.test(res)
cat("  W =", round(sw_res$statistic, 4),
    "| p =", round(sw_res$p.value, 4), "\n")
cat("  -> p > .05 supports normality of residuals.\n\n")

# ------------------------------------------------
# B. Homoscedasticity: Levene's test on residuals
#    Tests whether residual variance differs across conditions
# ------------------------------------------------

cat("B. Levene's Test (homoscedasticity of residuals across condition)\n")
dataset$residuals_lmm <- res
levene_result <- car::leveneTest(residuals_lmm ~ condition, data = dataset)
print(levene_result)
cat("  -> p > .05 supports equal variance across conditions.\n\n")

# ------------------------------------------------
# C. Singularity & convergence
# ------------------------------------------------

cat("C. Singularity check\n")
cat("  Singular:", isSingular(lmm_full), "\n")
cat("  (Only participant_id is a random effect; singularity\n")
cat("   is less likely than with crossed random effects.)\n\n")

cat("D. Convergence check\n")
conv_msgs <- lmm_full@optinfo$conv$lme4$messages
if (is.null(conv_msgs)) {
  cat("  No convergence warnings.\n\n")
} else {
  cat("  Warnings:\n"); print(conv_msgs); cat("\n")
}

# ------------------------------------------------
# D. Diagnostic plots: residuals
# ------------------------------------------------

p_res_hist <- ggplot(data.frame(res), aes(x = res)) +
  geom_histogram(bins = 20, color = "black", fill = "steelblue") +
  theme_minimal() +
  labs(title = "A. Residual Histogram", x = "Residuals", y = "Count")

p_res_qq <- ggplot(data.frame(res), aes(sample = res)) +
  stat_qq() + stat_qq_line() +
  theme_minimal() +
  labs(title = "B. Residual QQ Plot")

p_res_fit <- ggplot(data.frame(fit, res), aes(x = fit, y = res)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  theme_minimal() +
  labs(title = "C. Residuals vs Fitted",
       x = "Fitted Values", y = "Residuals")

p_scale_loc <- ggplot(data.frame(fit, res), aes(x = fit, y = sqrt(abs(res)))) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  theme_minimal() +
  labs(title = "D. Scale-Location",
       x = "Fitted Values", y = "√|Residuals|")

post_plot <- (p_res_hist | p_res_qq) / (p_res_fit | p_scale_loc)
print(post_plot)
ggsave(file.path(OUT_DIR, "post_model_diagnostics.png"),
       post_plot, width = 10, height = 7)

cat("Post-model diagnostic plots saved.\n\n")


# ================================================================
# 9. ESTIMATED MARGINAL MEANS & PAIRWISE CONTRASTS
# ================================================================

cat("=== Estimated Marginal Means ===\n")
cat("(Averaged over snippet_id levels, as snippet is a fixed covariate)\n\n")

# Average over snippet_id since it is a fixed covariate,
# not a grouping factor of primary interest.
emm <- emmeans(lmm_full, pairwise ~ condition:version,
               weights = "proportional")
emm_summary <- summary(emm$emmeans)

# Back-transform to minutes
emm_summary <- emm_summary %>%
  mutate(
    est_minutes   = round(exp(emmean), 2),
    lower_minutes = round(exp(lower.CL), 2),
    upper_minutes = round(exp(upper.CL), 2)
  )

print(emm_summary)

cat("\n=== Pairwise Contrasts (Bonferroni) ===\n")
print(summary(emm$contrasts, adjust = "bonferroni"))


# ================================================================
# 10. EFFECT SIZES
# ================================================================

cat("\n=== Effect Sizes (Cohen's d) ===\n")
print(eff_size(emm, sigma = sigma(lmm_full), edf = df.residual(lmm_full)))


# ================================================================
# 11. FINAL SUMMARY
# ================================================================

cat("\n=============================================================\n")
cat(" FINAL REPORTABLE SUMMARY\n")
cat("=============================================================\n\n")

cat("Model: log(time) ~ condition * version + snippet_id + (1|participant_id)\n\n")
cat("Snippet controlled as FIXED effect (3 levels — too few for reliable\n")
cat("random-effect variance estimation; Gelman & Hill, 2007).\n\n")

cat("Fixed Effects (Type III):\n"); print(anova(lmm_full, type = 3))
cat("\nSnippet Coefficients:\n")
print(summary(lmm_full)$coefficients[
  grep("snippet_id", rownames(summary(lmm_full)$coefficients)), ,
  drop = FALSE
])
cat("\nEMMs (back-transformed to minutes):\n"); print(emm_summary)
cat("\nPairwise Contrasts (Bonferroni):\n")
print(summary(emm$contrasts, adjust = "bonferroni"))
cat("\nEffect Sizes (Cohen's d):\n")
print(eff_size(emm, sigma = sigma(lmm_full), edf = df.residual(lmm_full)))
cat("\nR-squared:\n"); print(performance::r2(lmm_full))
cat("\nICC (participant):\n"); print(performance::icc(lmm_full))
cat("\nLRT (snippet fixed effect justified):\n"); print(lrt)
cat("\nSingular:", isSingular(lmm_full), "\n")

cat("\n=============================================================\n")
cat(" END OF ANALYSIS\n")
cat("=============================================================\n")