# =============================================================================
# 02_Phase2_EDA.R  -  Role 1: region merge, country aggregation and EDA
# ITS66804 Statistical Inference & Modeling - World Happiness Project
# Author: Dinesh Devaendran (0353260), Role 1 - exploratory data analysis
# Report: Section III (Table I, Figures 1-5)
# Input : output/world_happiness_clean.csv (from 01_Phase1_Preprocessing.R)
#         world-happiness-report-2021.csv (regional classifications)
# Output: output/phase2_eda/ - Table I, Figures 1-5 and supporting CSVs
# Packages: tidyverse (installed automatically if missing)
#
# What this script does
#   1. Adds each country's region from the WHR 2021 file (for description only;
#      region is NOT used as a predictor in the regression).
#   2. Averages each country over its years -> 155 rows, one per country. The
#      regression in 04_Phase2_MLR.R uses this same unit, because repeated
#      yearly scores of one country are not independent observations.
#   3. Builds Table I (descriptive statistics) and Figures 1-5 (histograms,
#      boxplots, scatterplots, correlation heatmap and the 2005-2020 trend).
# =============================================================================

# 1. Load required packages
# Install any package that is missing, then load them. tidyverse already
# contains ggplot2, readr, dplyr and tidyr; they are listed separately so
# that each library() call below is explicit.

packages <- c("tidyverse", "ggplot2", "readr", "dplyr", "tidyr")
new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
if(length(new_packages) > 0) install.packages(new_packages)

library(tidyverse)  # data manipulation and plotting
library(ggplot2)    # all figures in this script
library(readr)      # read_csv() / write_csv()
library(dplyr)      # group_by(), summarise(), mutate(), joins
library(tidyr)      # pivot_longer() for faceted plots

# 2. Set working directory and create output folder
# All files from this script are written to output/phase2_eda/.

out_dir <- file.path("output", "phase2_eda")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 3. Import datasets
# Use the cleaned Phase 1 file (1,744 complete country-years). It is looked
# for in output/ first (where 01_Phase1_Preprocessing.R saves it), then in
# the working directory. The raw file must NOT be used here.

clean_file <- if(file.exists("output/world_happiness_clean.csv")) {
  "output/world_happiness_clean.csv"
} else if(file.exists("world_happiness_clean.csv")) {
  "world_happiness_clean.csv"
} else {
  stop("Cannot find world_happiness_clean.csv. Please place the Phase 1 cleaned dataset in the working directory or output folder.")
}

# The WHR 2021 cross-section is needed only for its "Regional indicator"
# column (e.g. "Western Europe", "Sub-Saharan Africa").
region_file <- "world-happiness-report-2021.csv"
if(!file.exists(region_file)) {
  stop("Cannot find world-happiness-report-2021.csv. Please place it in the working directory.")
}

happiness <- read_csv(clean_file, show_col_types = FALSE)
happiness_2021 <- read_csv(region_file, show_col_types = FALSE)

# 4. Select variables for analysis
# The six candidate predictors (X1-X6) of the target Life Ladder (Y).

main_predictors <- c(
  "Log GDP per capita",
  "Social support",
  "Healthy life expectancy at birth",
  "Freedom to make life choices",
  "Generosity",
  "Perceptions of corruption"
)

# Stop early with a clear message if any required column is missing
# (for example, if the wrong CSV file was loaded).
required_columns <- c("Country name", "year", "Life Ladder", main_predictors)
missing_columns <- setdiff(required_columns, names(happiness))
if(length(missing_columns) > 0) {
  stop(paste("Missing columns:", paste(missing_columns, collapse = ", ")))
}

# 5. Merge regional information
# Find the country and region columns in the 2021 file (allowing for small
# differences in column names), then join the two files by country name.

country_column <- intersect(c("Country name", "Country", "country"), names(happiness_2021))[1]
region_column <- intersect(c("Regional indicator", "Region", "region"), names(happiness_2021))[1]

if(is.na(country_column) || is.na(region_column)) {
  stop("Country name or regional indicator column was not found in the 2021 dataset.")
}

# A matching key: country names in lower case with extra spaces removed, so
# that "Hong Kong S.A.R. of China" and "hong kong s.a.r. of china" match.
# distinct() keeps one region per country.
region_data <- happiness_2021 %>%
  transmute(
    country_key = str_to_lower(str_squish(as.character(.data[[country_column]]))),
    Region = as.character(.data[[region_column]])
  ) %>%
  filter(!is.na(country_key), !is.na(Region), Region != "") %>%
  distinct(country_key, .keep_all = TRUE)

# Left join: every country-year is kept, even if its country has no region
# in the 2021 file (its Region is then NA).
happiness <- happiness %>%
  select(-any_of("Region")) %>%
  mutate(country_key = str_to_lower(str_squish(as.character(`Country name`)))) %>%
  left_join(region_data, by = "country_key") %>%
  select(-country_key)

# Report how many rows and countries could not be given a region.
cat("\nREGION MERGING SUMMARY\n")
cat("Total observations:", nrow(happiness), "\n")
cat("Countries:", n_distinct(happiness$`Country name`), "\n")
cat("Observations without Region:", sum(is.na(happiness$Region)), "\n")
cat("Countries without Region:",
    n_distinct(happiness$`Country name`[is.na(happiness$Region)]), "\n")

write_csv(happiness, file.path(out_dir, "world_happiness_with_region.csv"))

# 6. Create one-row-per-country dataset
# Each country's Life Ladder and six predictors are averaged over all its
# observed years (2005-2020). Number_of_Years records how many years each
# average is based on. Result: 155 countries (the unit used in Table I,
# Figures 1-4 and the regression model).

country_level <- happiness %>%
  group_by(`Country name`) %>%
  summarise(
    Region = if(all(is.na(Region))) NA_character_ else first(Region[!is.na(Region)]),
    Number_of_Years = n_distinct(year),
    across(all_of(c("Life Ladder", main_predictors)), ~mean(.x, na.rm = TRUE)),
    .groups = "drop"
  )

cat("\nCOUNTRY-LEVEL DATASET SUMMARY\n")
cat("Total countries:", nrow(country_level), "\n")
print(summary(country_level))

write_csv(country_level, file.path(out_dir, "country_level_dataset.csv"))

# 6b. Table I: country-level descriptive statistics (N = 155)
# Skewness is the adjusted Fisher-Pearson coefficient (G1), the same formula
# used by SPSS and Excel's SKEW() function.

skewness_g1 <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  m <- mean(x)
  g1 <- (sum((x - m)^3) / n) / (sum((x - m)^2) / n)^1.5  # population skewness
  g1 * sqrt(n * (n - 1)) / (n - 2)                       # small-sample adjustment
}

# One row per variable: mean, SD, minimum, median, maximum and skewness.
table_vars <- c("Number_of_Years", "Life Ladder", main_predictors)
table_1 <- tibble(
  Variable = table_vars,
  Mean     = sapply(table_vars, function(v) mean(country_level[[v]])),
  SD       = sapply(table_vars, function(v) sd(country_level[[v]])),
  Min      = sapply(table_vars, function(v) min(country_level[[v]])),
  Median   = sapply(table_vars, function(v) median(country_level[[v]])),
  Max      = sapply(table_vars, function(v) max(country_level[[v]])),
  Skewness = sapply(table_vars, function(v) skewness_g1(country_level[[v]]))
)
table_1$Skewness[table_1$Variable == "Number_of_Years"] <- NA  # not reported

cat("\nTABLE I: COUNTRY-LEVEL DESCRIPTIVE STATISTICS (N = 155)\n")
print(table_1 %>% mutate(across(Mean:Max, ~round(.x, 4)),
                         Skewness = round(Skewness, 2)), width = Inf)
write_csv(table_1, file.path(out_dir, "Table_I_Descriptive_Statistics.csv"))

# 7. Prepare variables for EDA
# Figures 1-4 use the country-level dataset (N = 155), the same unit of
# analysis as Table I and the regression model.
# pivot_longer() stacks the seven variables into one column so that
# facet_wrap() can draw one small panel per variable.

eda_variables <- c("Life Ladder", main_predictors)
eda_long <- country_level %>%
  select(all_of(eda_variables)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value")

# 8. Histograms (Figure 1)
# Shape of each distribution: symmetry, skewness and possible outliers.
# scales = "free" gives every panel its own axes, because the variables are
# on different scales (0-10, 0-1, years, log dollars).

histogram_plot <- ggplot(eda_long, aes(x = Value)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  facet_wrap(~Variable, scales = "free", ncol = 3) +
  labs(
    title = "Distribution of Life Ladder and Socioeconomic Indicators (Country-Level, N = 155)",
    x = "Value", y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 9, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

print(histogram_plot)
ggsave(file.path(out_dir, "Figure_1_Histograms.png"), histogram_plot, width = 12, height = 8, dpi = 300)

# 9. Boxplots (Figure 2)
# Median, spread and outliers (red points beyond 1.5 x IQR) of each variable.
# Low-corruption countries such as Denmark appear as lower-tail outliers.

boxplot_data <- country_level %>%
  select(all_of(eda_variables)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value")

boxplot_plot <- ggplot(boxplot_data, aes(x = Variable, y = Value)) +
  geom_boxplot(fill = "skyblue", color = "black", outlier.color = "red") +
  facet_wrap(~Variable, scales = "free", ncol = 3) +
  labs(
    title = "Boxplots of Life Ladder and Socioeconomic Indicators (Country-Level, N = 155)",
    x = NULL, y = "Value"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_blank(),   # the panel title already names the variable
    axis.ticks.x = element_blank(),
    strip.text = element_text(size = 9, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

print(boxplot_plot)
ggsave(file.path(out_dir, "Figure_2_Boxplots.png"), boxplot_plot, width = 12, height = 8, dpi = 300)

# 10. Scatterplots against Life Ladder (Figure 3)
# Bivariate screening before the regression: each predictor (x) against
# Life Ladder (y), with a least-squares line and its 95% confidence band.
# Used to judge whether each relationship is roughly linear.

scatter_data <- country_level %>%
  select(`Life Ladder`, all_of(main_predictors)) %>%
  pivot_longer(
    cols = all_of(main_predictors),
    names_to = "Predictor",
    values_to = "Predictor_Value"
  )

scatter_plot <- ggplot(scatter_data, aes(x = Predictor_Value, y = `Life Ladder`)) +
  geom_point(alpha = 0.4, color = "steelblue", size = 1.5) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +   # straight-line fit
  facet_wrap(~Predictor, scales = "free_x", ncol = 3) +
  labs(
    title = "Relationships Between Socioeconomic Indicators and Life Ladder (Country-Level, N = 155)",
    x = "Predictor Value", y = "Life Ladder"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 9, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

print(scatter_plot)
ggsave(file.path(out_dir, "Figure_3_Scatterplots.png"), scatter_plot, width = 12, height = 8, dpi = 300)

# 11. Correlation heatmap (Figure 4)
# Pearson correlations between all seven variables. Row "Life Ladder" answers
# RQ2 (strength of each link with happiness); large correlations between two
# predictors (e.g. log GDP and life expectancy, r = .86) warn of
# multicollinearity, which is checked with VIF in 04_Phase2_MLR.R.

correlation_data <- country_level %>% select(all_of(eda_variables))
correlation_matrix <- cor(correlation_data, use = "pairwise.complete.obs", method = "pearson")

# Long format (one row per pair of variables) for geom_tile().
correlation_long <- as.data.frame(as.table(correlation_matrix)) %>%
  rename(Variable1 = Var1, Variable2 = Var2, Correlation = Freq)

correlation_plot <- ggplot(
  correlation_long,
  aes(x = Variable1, y = Variable2, fill = Correlation)
) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Correlation)), size = 3) +  # r in each cell
  scale_fill_gradient2(                                             # blue = negative,
    low = "blue", mid = "white", high = "red",                      # red = positive
    midpoint = 0, limits = c(-1, 1)
  ) +
  labs(title = "Country-Level Correlation Heatmap (N = 155)", x = NULL, y = NULL, fill = "Correlation") +
  coord_fixed() +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    axis.text.y = element_text(size = 8),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

print(correlation_plot)
ggsave(file.path(out_dir, "Figure_4_Correlation_Heatmap.png"), correlation_plot, width = 11, height = 9, dpi = 300)
write_csv(correlation_long, file.path(out_dir, "correlation_results.csv"))
cat("\nCorrelations with Life Ladder (country level):\n")
print(round(correlation_matrix["Life Ladder", ], 2))

# 12. Happiness trend from 2005 to 2020 (Figure 5)
# The trend uses all 1,744 country-years, averaged by year (RQ1: change over
# time). Number_of_Countries shows how many countries are in each year's mean.

happiness_trend <- happiness %>%
  group_by(year) %>%
  summarise(
    Average_Life_Ladder = mean(`Life Ladder`, na.rm = TRUE),
    Number_of_Countries = n_distinct(`Country name`),
    .groups = "drop"
  )

trend_plot <- ggplot(happiness_trend, aes(x = year, y = Average_Life_Ladder)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "darkred", size = 2) +
  scale_x_continuous(breaks = 2005:2020) +   # one tick per year
  labs(
    title = "Average National Happiness Trend (2005-2020)",
    x = "Year", y = "Average Life Ladder"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

print(trend_plot)
ggsave(file.path(out_dir, "Figure_5_Happiness_Trend.png"), trend_plot, width = 11, height = 6, dpi = 300)
write_csv(happiness_trend, file.path(out_dir, "happiness_trend_results.csv"))

# 13. Regional comparison (supplementary; not used in the report or models)
# Average Life Ladder, GDP and social support per region, for background
# only. Country-years without a region are left out of this summary.

regional_summary <- happiness %>%
  filter(!is.na(Region)) %>%
  group_by(Region) %>%
  summarise(
    Average_Life_Ladder = mean(`Life Ladder`, na.rm = TRUE),
    Average_GDP = mean(`Log GDP per capita`, na.rm = TRUE),
    Average_Social_Support = mean(`Social support`, na.rm = TRUE),
    Number_of_Countries = n_distinct(`Country name`),
    .groups = "drop"
  )

# Horizontal bar chart, regions sorted from least to most happy.
regional_plot <- ggplot(
  regional_summary,
  aes(x = reorder(Region, Average_Life_Ladder), y = Average_Life_Ladder)
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Average Life Ladder by Region",
    x = "Region", y = "Average Life Ladder"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(regional_plot)
ggsave(file.path(out_dir, "Supplementary_Regional_Comparison.png"), regional_plot, width = 10, height = 6, dpi = 300)
write_csv(regional_summary, file.path(out_dir, "regional_summary.csv"))

# 14. Final output summary
# Print what was done and list every file written to output/phase2_eda/.

cat("\n====================================\n")
cat("ROLE 1 ANALYSIS COMPLETED\n")
cat("====================================\n")
cat("Country-year observations:", nrow(happiness), "\n")
cat("Countries in country-level dataset:", nrow(country_level), "\n")
cat("Missing regional observations:", sum(is.na(happiness$Region)), "\n")

cat("\nFiles exported to", out_dir, ":\n")
cat("1. world_happiness_with_region.csv\n")
cat("2. country_level_dataset.csv\n")
cat("3. Table_I_Descriptive_Statistics.csv\n")
cat("4. Figure_1_Histograms.png\n")
cat("5. Figure_2_Boxplots.png\n")
cat("6. Figure_3_Scatterplots.png\n")
cat("7. Figure_4_Correlation_Heatmap.png\n")
cat("8. Figure_5_Happiness_Trend.png\n")
cat("9. Supplementary_Regional_Comparison.png\n")
cat("10. correlation_results.csv\n")
cat("11. happiness_trend_results.csv\n")
cat("12. regional_summary.csv\n")
cat("\nRole 1 analysis finished.\n")
