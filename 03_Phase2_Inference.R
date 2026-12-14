# =============================================================================
# 03_Phase2_Inference.R  -  Role 2: CLT, confidence intervals and hypothesis tests
# Author: Jenelle Lee Chai Ern (0364172), Role 2 - statistical inference
# (Report Section IV)
# World Happiness Report (2005-2020) - cleaned data from Phase 1
# =============================================================================
# Input : output/world_happiness_clean.csv (from 01_Phase1_Preprocessing.R)
# Output: output/phase2_inference/ - Tables II-IV and Figures 6-9
# Uses base R only (no extra packages needed).
# =============================================================================

# -----------------------------------------------------------------------------
# STEP 0: LOAD THE CLEANED DATA
# -----------------------------------------------------------------------------

# Use the cleaned file if it is in the working directory; otherwise let the
# user pick it. IMPORTANT: choose world_happiness_clean.csv, NOT the raw file.
input_file <- if (file.exists(file.path("output", "world_happiness_clean.csv"))) {
  file.path("output", "world_happiness_clean.csv")
} else if (file.exists("world_happiness_clean.csv")) {
  "world_happiness_clean.csv"
} else {
  file.choose()
}

happy <- read.csv(input_file, check.names = FALSE)

# Safety check: the cleaned file has 1,744 rows and no missing predictors
cat("Rows loaded:", nrow(happy), "(expected 1744)\n")
if (nrow(happy) != 1744) {
  warning("Row count is not 1744 - you may have loaded the raw file.")
}

# Folder for Phase 2 outputs, beside the input CSV
output_dir <- file.path(dirname(normalizePath(input_file)), "phase2_inference")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

set.seed(123)   # makes the simulation and bootstrap results reproducible
alpha <- 0.05   # significance level used for all tests


# =============================================================================
# PART A: SAMPLING DISTRIBUTIONS, CLT AND CONFIDENCE INTERVALS
# =============================================================================

# -----------------------------------------------------------------------------
# STEP A1: CENTRAL LIMIT THEOREM SIMULATION
# -----------------------------------------------------------------------------
# Perceptions of corruption is strongly left-skewed (skew about -1.55).
# We repeatedly draw samples of size n, record each sample mean, and check
# whether the distribution of those means becomes normal as n increases.

clt_var <- "Perceptions of corruption"
x <- happy[[clt_var]]

# Sample skewness (same formula as Phase 1)
skewness <- function(y) mean((y - mean(y))^3) / (mean((y - mean(y))^2)^(3/2))

sizes <- c(5, 30, 100)   # small, medium and large sample sizes
B     <- 5000            # number of repeated samples

clt_table <- data.frame()
clt_means <- list()

for (n in sizes) {
  means <- replicate(B, mean(sample(x, n, replace = TRUE)))
  clt_means[[as.character(n)]] <- means
  
  clt_table <- rbind(clt_table, data.frame(
    Sample_Size     = n,
    Mean_of_Means   = round(mean(means), 4),
    Simulated_SE    = round(sd(means), 4),
    Theoretical_SE  = round(sd(x) / sqrt(n), 4),   # sigma / sqrt(n)
    Skew_of_Means   = round(skewness(means), 3)
  ))
}

cat("\nPopulation (sample) mean:", round(mean(x), 4),
    "| SD:", round(sd(x), 4),
    "| Skew of raw data:", round(skewness(x), 3), "\n")
print(clt_table, row.names = FALSE)

# Standard error for our full sample size
cat("SE of the mean at n =", length(x), ":",
    round(sd(x) / sqrt(length(x)), 5), "\n")

# Figure 6: raw distribution vs sampling distributions of the mean
png(file.path(output_dir, "Figure_6_CLT_Simulation.png"),
    width = 1600, height = 1200, res = 160)
par(mfrow = c(2, 2))

hist(x, main = "Raw data (left-skewed)", xlab = clt_var,
     col = "grey", border = "white")

for (n in sizes) {
  m <- clt_means[[as.character(n)]]
  hist(m, breaks = 40, freq = FALSE,
       main = paste("Sampling distribution of the mean, n =", n),
       xlab = "Sample mean", col = "steelblue", border = "white")
  # Overlay the normal curve predicted by the CLT
  curve(dnorm(x, mean = mean(happy[[clt_var]]),
              sd = sd(happy[[clt_var]]) / sqrt(n)),
        add = TRUE, lwd = 2, col = "red")
}
dev.off()


# -----------------------------------------------------------------------------
# STEP A2: 95% CONFIDENCE INTERVALS
# -----------------------------------------------------------------------------
# Formula: mean +/- t* x (s / sqrt(n)), where t* = qt(0.975, df = n - 1)

ci_vars <- c("Life Ladder", "Log GDP per capita", "Social support")

ci_table <- data.frame()

for (v in ci_vars) {
  y  <- happy[[v]]
  n  <- length(y)
  m  <- mean(y)
  s  <- sd(y)
  se <- s / sqrt(n)
  t_crit <- qt(1 - alpha / 2, df = n - 1)
  
  # t-based CI calculated by hand
  lower <- m - t_crit * se
  upper <- m + t_crit * se
  
  # Check with R's built-in t.test()
  tt <- t.test(y, conf.level = 0.95)$conf.int
  
  # Bootstrap percentile CI (2,000 resamples) as a robustness check
  boot_means <- replicate(2000, mean(sample(y, n, replace = TRUE)))
  boot_ci <- quantile(boot_means, c(0.025, 0.975))
  
  ci_table <- rbind(ci_table, data.frame(
    Variable      = v,
    n             = n,
    Mean          = round(m, 4),
    SD            = round(s, 4),
    SE            = round(se, 5),
    t_critical    = round(t_crit, 4),
    CI_Lower      = round(lower, 4),
    CI_Upper      = round(upper, 4),
    ttest_Lower   = round(tt[1], 4),
    ttest_Upper   = round(tt[2], 4),
    Boot_Lower    = round(boot_ci[1], 4),
    Boot_Upper    = round(boot_ci[2], 4),
    Margin_of_Err = round(t_crit * se, 4)
  ))
}

print(ci_table, row.names = FALSE)

# Robustness check: the rows are repeated country-years, so they are not
# fully independent. Recompute the Life Ladder CI using one value per
# country (the country mean), which gives 155 independent observations.
country_means <- tapply(happy[["Life Ladder"]], happy[["Country name"]], mean)
ci_country <- t.test(country_means)$conf.int
cat("\nLife Ladder 95% CI using country means (n =", length(country_means), "):",
    round(ci_country[1], 4), "to", round(ci_country[2], 4), "\n")


# =============================================================================
# PART B: HYPOTHESIS TESTING (alpha = 0.05)
# =============================================================================

# Helper to report p-values neatly
fmt_p <- function(p) ifelse(p < 0.001, "< .001", formatC(p, format = "f", digits = 3))

# -----------------------------------------------------------------------------
# TEST 1: WELCH INDEPENDENT-SAMPLES t-TEST
# Does mean Life Ladder differ between higher- and lower-income country-years?
# -----------------------------------------------------------------------------
# H0: mu_high = mu_low   (no difference in mean Life Ladder)
# Ha: mu_high != mu_low  (two-sided)

gdp_median <- median(happy[["Log GDP per capita"]])
happy$Income_Group <- factor(
  ifelse(happy[["Log GDP per capita"]] >= gdp_median, "Higher income", "Lower income"),
  levels = c("Lower income", "Higher income")
)

cat("\n===== TEST 1: Welch t-test =====\n")
cat("Median Log GDP per capita (split point):", round(gdp_median, 3), "\n")
print(table(happy$Income_Group))

# Group descriptives
print(aggregate(happy[["Life Ladder"]], by = list(Group = happy$Income_Group),
                FUN = function(z) c(mean = mean(z), sd = sd(z), n = length(z))))

# Assumption check 1: equal variances (F-test). If unequal, Welch is correct.
print(var.test(happy[["Life Ladder"]] ~ happy$Income_Group))

# Assumption check 2: normality - with n > 800 per group the CLT applies,
# so we inspect Q-Q plots rather than rely on Shapiro-Wilk.

# Welch t-test (does not assume equal variances)
t1 <- t.test(happy[["Life Ladder"]] ~ happy$Income_Group, var.equal = FALSE)
print(t1)

# Effect size: Cohen's d (pooled SD)
g_low  <- happy[["Life Ladder"]][happy$Income_Group == "Lower income"]
g_high <- happy[["Life Ladder"]][happy$Income_Group == "Higher income"]
pooled_sd <- sqrt(((length(g_low) - 1) * var(g_low) +
                     (length(g_high) - 1) * var(g_high)) /
                    (length(g_low) + length(g_high) - 2))
cohens_d <- (mean(g_high) - mean(g_low)) / pooled_sd
cat("Cohen's d:", round(cohens_d, 3), "\n")

# Robustness check on independent data: same test using country means
cm <- aggregate(cbind(`Life Ladder`, `Log GDP per capita`) ~ `Country name`,
                data = happy, FUN = mean)
cm$Income_Group <- ifelse(cm[["Log GDP per capita"]] >= median(cm[["Log GDP per capita"]]),
                          "Higher income", "Lower income")
t1_country <- t.test(cm[["Life Ladder"]] ~ cm$Income_Group, var.equal = FALSE)
cat("\nRobustness (country means, n =", nrow(cm), "): t =",
    round(t1_country$statistic, 3), ", df =", round(t1_country$parameter, 1),
    ", p =", fmt_p(t1_country$p.value), "\n")


# -----------------------------------------------------------------------------
# TEST 2: ONE-WAY ANOVA
# Does mean Life Ladder differ across three time periods?
# -----------------------------------------------------------------------------
# H0: mu_2005-2010 = mu_2011-2015 = mu_2016-2020
# Ha: at least one period mean differs

happy$Period <- cut(happy$year,
                    breaks = c(2004, 2010, 2015, 2020),
                    labels = c("2005-2010", "2011-2015", "2016-2020"))

cat("\n===== TEST 2: One-way ANOVA =====\n")
print(table(happy$Period))
print(aggregate(happy[["Life Ladder"]], by = list(Period = happy$Period),
                FUN = function(z) c(mean = mean(z), sd = sd(z), n = length(z))))

# Assumption check: equal variances across groups
print(bartlett.test(happy[["Life Ladder"]] ~ happy$Period))

# Standard one-way ANOVA
aov_model <- aov(happy[["Life Ladder"]] ~ happy$Period)
aov_sum <- summary(aov_model)
print(aov_sum)

# Welch's ANOVA (use this if Bartlett's test shows unequal variances)
welch_aov <- oneway.test(happy[["Life Ladder"]] ~ happy$Period, var.equal = FALSE)
print(welch_aov)

# Effect size: eta-squared = SS_between / SS_total
ss <- aov_sum[[1]][["Sum Sq"]]
eta_sq <- ss[1] / sum(ss)
cat("Eta-squared:", round(eta_sq, 4), "\n")

# Post-hoc comparisons (only meaningful if the ANOVA is significant)
anova_p <- aov_sum[[1]][["Pr(>F)"]][1]
if (anova_p < alpha) {
  print(TukeyHSD(aov_model))
} else {
  cat("ANOVA not significant - no post-hoc test needed.\n")
}


# -----------------------------------------------------------------------------
# TEST 3: CHI-SQUARE TEST OF INDEPENDENCE
# Is high happiness associated with high social support?
# -----------------------------------------------------------------------------
# H0: Happiness level and social support level are independent
# Ha: Happiness level and social support level are associated

happy$Happiness_Level <- factor(
  ifelse(happy[["Life Ladder"]] >= median(happy[["Life Ladder"]]), "High", "Low"),
  levels = c("Low", "High"))
happy$Support_Level <- factor(
  ifelse(happy[["Social support"]] >= median(happy[["Social support"]]), "High", "Low"),
  levels = c("Low", "High"))

cat("\n===== TEST 3: Chi-square test =====\n")
cont_table <- table(Social_Support = happy$Support_Level,
                    Happiness = happy$Happiness_Level)
print(cont_table)

chi <- chisq.test(cont_table, correct = FALSE)
print(chi)

# Assumption check: all expected counts should be at least 5
cat("Expected counts:\n")
print(round(chi$expected, 1))

# Effect size: Cramer's V
cramers_v <- sqrt(unname(chi$statistic) /
                    (sum(cont_table) * (min(dim(cont_table)) - 1)))
cat("Cramer's V:", round(cramers_v, 3), "\n")


# -----------------------------------------------------------------------------
# STEP B4: SUMMARY TABLE OF ALL TESTS
# -----------------------------------------------------------------------------

test_summary <- data.frame(
  Test = c("Welch independent t-test",
           "One-way ANOVA",
           "Chi-square test of independence"),
  H0 = c("Mean Life Ladder is equal for higher- and lower-income country-years",
         "Mean Life Ladder is equal across 2005-2010, 2011-2015 and 2016-2020",
         "Happiness level and social support level are independent"),
  Ha = c("Mean Life Ladder differs between income groups",
         "At least one period mean differs",
         "Happiness level and social support level are associated"),
  Statistic = c(paste0("t = ", round(t1$statistic, 3)),
                paste0("F = ", round(aov_sum[[1]][["F value"]][1], 3)),
                paste0("X2 = ", round(chi$statistic, 3))),
  df = c(round(t1$parameter, 1),
         paste(aov_sum[[1]][["Df"]], collapse = ", "),
         chi$parameter),
  p_value = c(fmt_p(t1$p.value), fmt_p(anova_p), fmt_p(chi$p.value)),
  Effect_Size = c(paste0("d = ", round(cohens_d, 3)),
                  paste0("eta2 = ", round(eta_sq, 4)),
                  paste0("V = ", round(cramers_v, 3))),
  Decision = ifelse(c(t1$p.value, anova_p, chi$p.value) < alpha,
                    "Reject H0", "Fail to reject H0")
)

cat("\n===== SUMMARY OF HYPOTHESIS TESTS =====\n")
print(test_summary, row.names = FALSE)


# =============================================================================
# FIGURES FOR PART B
# =============================================================================

# Figure 7: Life Ladder by income group (Test 1)
png(file.path(output_dir, "Figure_7_LifeLadder_by_Income.png"),
    width = 1400, height = 1000, res = 160)
boxplot(happy[["Life Ladder"]] ~ happy$Income_Group,
        col = c("lightgray", "steelblue"),
        main = "Life Ladder by Income Group",
        xlab = "", ylab = "Life Ladder (0-10)")
dev.off()

# Figure 8: Life Ladder by period (Test 2)
png(file.path(output_dir, "Figure_8_LifeLadder_by_Period.png"),
    width = 1400, height = 1000, res = 160)
boxplot(happy[["Life Ladder"]] ~ happy$Period,
        col = "steelblue",
        main = "Life Ladder by Period",
        xlab = "Period", ylab = "Life Ladder (0-10)")
dev.off()

# Figure 9: normality checks (Q-Q plots) for Tests 1 and 2
png(file.path(output_dir, "Figure_9_QQ_Plots.png"),
    width = 1800, height = 700, res = 160)
par(mfrow = c(1, 3))
qqnorm(g_low, main = "Q-Q: Lower income");   qqline(g_low, col = "red")
qqnorm(g_high, main = "Q-Q: Higher income"); qqline(g_high, col = "red")
qqnorm(residuals(aov_model), main = "Q-Q: ANOVA residuals")
qqline(residuals(aov_model), col = "red")
dev.off()


# =============================================================================
# EXPORT TABLES
# =============================================================================

write.csv(clt_table, file.path(output_dir, "Table_II_CLT_Simulation.csv"),
          row.names = FALSE)
write.csv(ci_table, file.path(output_dir, "Table_III_Confidence_Intervals.csv"),
          row.names = FALSE)
write.csv(test_summary, file.path(output_dir, "Table_IV_Hypothesis_Tests.csv"),
          row.names = FALSE)

cat("\nAll outputs saved in:", normalizePath(output_dir), "\n")
