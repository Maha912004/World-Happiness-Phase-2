# =============================================================================
# 01_Phase1_Preprocessing.R  -  Phase 1 data preprocessing (whole group)
# ITS66804 Statistical Inference & Modeling - World Happiness Project
# Authors: all five members (Phase 1) - Tulin Abdullah M. Farasani (0388674),
#          Dinesh Devaendran (0353260), Jenelle Lee Chai Ern (0364172),
#          Wong Chin Wen (0374047), Maha Abdullah Ahmed (0388264)
# Input : world-happiness-report.csv (raw WHR panel, 1,949 country-years)
# Output: output/world_happiness_clean.csv (1,744 complete country-years)
#         plus the Phase 1 tables and figures, all in the "output" folder.
# Run this script first (or run everything with 00_Run_All.R).
# Phase 2 change: fileEncoding = "UTF-8-BOM" in read.csv(), because the raw
# CSV starts with a byte-order mark that otherwise corrupts the first column
# name ("Country name") on some systems.
# =============================================================================

# PHASE 1: DATA PREPROCESSING
# World Happiness Report (2005-2020)

# STEP 1: Load the dataset

# Place world-happiness-report.csv in the working directory, or select it
# using the file chooser when prompted.
input_file <- if (file.exists("world-happiness-report.csv")) {
  "world-happiness-report.csv"
} else {
  file.choose()
}

happiness <- read.csv(input_file, check.names = FALSE,
                      fileEncoding = "UTF-8-BOM")  # the CSV starts with a byte-order mark

# Create the output folder beside the source CSV, regardless of RStudio's
# working directory. The original source CSV is never overwritten.
output_dir <- file.path(dirname(normalizePath(input_file)), "output")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# Check required fields before processing.
required_columns <- c(
  "Country name", "year", "Life Ladder", "Log GDP per capita",
  "Social support", "Healthy life expectancy at birth",
  "Freedom to make life choices", "Generosity",
  "Perceptions of corruption", "Positive affect", "Negative affect"
)
missing_columns <- setdiff(required_columns, names(happiness))
if (length(missing_columns) > 0) {
  stop("The dataset is missing columns: ", paste(missing_columns, collapse = ", "))
}

# Check number of rows and columns
dim(happiness)

# Display column names
names(happiness)

# Display the first six rows
head(happiness)

# STEP 2: DATA INTEGRITY CHECKS

# Check the structure of the dataset
str(happiness)

# Count the number of countries
length(unique(happiness[["Country name"]]))

# Check the years covered
range(happiness[["year"]])

# Check duplicate country-year records
sum(duplicated(happiness[c("Country name", "year")]))

# Check missing or blank country names
sum(
  is.na(happiness[["Country name"]]) |
    trimws(happiness[["Country name"]]) == ""
)

# Check invalid Life Ladder scores (valid range: 0-10)
sum(
  happiness[["Life Ladder"]] < 0 |
    happiness[["Life Ladder"]] > 10,
  na.rm = TRUE
)

# Check invalid values for proportion variables (0-1)
proportion_vars <- c(
  "Social support",
  "Freedom to make life choices",
  "Perceptions of corruption",
  "Positive affect",
  "Negative affect"
)

sapply(proportion_vars, function(v) {
  sum(
    happiness[[v]] < 0 | happiness[[v]] > 1,
    na.rm = TRUE
  )
})

# Check invalid healthy life expectancy values
sum(
  happiness[["Healthy life expectancy at birth"]] < 0 |
    happiness[["Healthy life expectancy at birth"]] > 100,
  na.rm = TRUE
)

# Check invalid years
sum(
  happiness[["year"]] < 2005 |
    happiness[["year"]] > 2020,
  na.rm = TRUE
)

# STEP 3: MISSING VALUE ANALYSIS

# Count missing values in each variable
missing_count <- colSums(is.na(happiness))

# Calculate missing percentages
missing_percent <- round(
  missing_count / nrow(happiness) * 100, 2
)

# Create missing values summary table
missing_table <- data.frame(
  Variable = names(happiness),
  Missing = as.integer(missing_count),
  Percentage = as.numeric(missing_percent)
)

# Display the table
print(missing_table, row.names = FALSE)

# Total missing cells
sum(is.na(happiness))

# Number of complete rows
sum(complete.cases(happiness))

# Number of incomplete rows
sum(!complete.cases(happiness))

# STEP 4: Check missing values in the main predictors

main_predictors <- c(
  "Log GDP per capita",
  "Social support",
  "Healthy life expectancy at birth",
  "Freedom to make life choices",
  "Generosity",
  "Perceptions of corruption"
)

# Complete rows for the regression model
sum(complete.cases(happiness[main_predictors]))

# Incomplete rows for the regression model
sum(!complete.cases(happiness[main_predictors]))

# Missing values in the six predictors
colSums(is.na(happiness[main_predictors]))

# STEP 5: EXAMINE MISSING DATA PATTERNS

# Count missing cells for the six predictors by year
missing_by_year <- aggregate(
  rowSums(is.na(happiness[main_predictors])),
  by = list(Year = happiness$year),
  FUN = sum
)

names(missing_by_year)[2] <- "Missing_Cells"

print(missing_by_year)


# Find countries with no observed values
# for a particular predictor

for (v in main_predictors) {
  
  country_check <- tapply(
    is.na(happiness[[v]]),
    happiness[["Country name"]],
    all
  )
  
  cat("\nVariable:", v, "\n")
  print(names(country_check)[country_check])
}

# STEP 6: EVALUATE MISSING DATA

# Identify complete and incomplete rows
complete_main <- complete.cases(
  happiness[main_predictors]
)

# Mean Life Ladder for complete rows
mean(happiness[["Life Ladder"]][complete_main])

# Mean Life Ladder for incomplete rows
mean(happiness[["Life Ladder"]][!complete_main])

# Compare the two groups
t.test(
  happiness[["Life Ladder"]][complete_main],
  happiness[["Life Ladder"]][!complete_main]
)

# Count missing values that cannot be filled
# using observations from the same country
for (v in main_predictors) {
  
  country_check <- tapply(
    is.na(happiness[[v]]),
    happiness[["Country name"]],
    all
  )
  
  affected <- names(country_check)[country_check]
  
  n_missing <- sum(
    is.na(happiness[[v]]) &
      happiness[["Country name"]] %in% affected
  )
  
  cat(v, "- Structurally missing cells:",
      n_missing, "\n")
}

# STEP 7: MISSING VALUE TREATMENT

# Create a copy of the original dataset
happiness_imp <- happiness

# Fill missing values between available years
for (v in main_predictors) {
  for (country in unique(happiness[["Country name"]])) {
    
    idx <- which(happiness[["Country name"]] == country)
    
    years <- happiness[["year"]][idx]
    values <- happiness[[v]][idx]
    observed <- !is.na(values)
    
    if (sum(observed) >= 2) {
      estimates <- approx(
        years[observed],
        values[observed],
        xout = years,
        rule = 1
      )$y
      
      fill <- is.na(values) & !is.na(estimates)
      happiness_imp[[v]][idx[fill]] <- estimates[fill]
    }
  }
}

# Compare missing values before and after interpolation
interpolation_table <- data.frame(
  Variable = main_predictors,
  Before = colSums(is.na(happiness[main_predictors])),
  After = colSums(is.na(happiness_imp[main_predictors]))
)
interpolation_table$Filled <- interpolation_table$Before - interpolation_table$After
print(interpolation_table, row.names = FALSE)

# STEP 8: REMOVE REMAINING INCOMPLETE ROWS

# Keep rows with complete main predictors
happiness_clean <- happiness_imp[
  complete.cases(happiness_imp[main_predictors]),
  , drop = FALSE
]

# Compare number of rows
cat("Rows before:", nrow(happiness), "\n")
cat("Rows after:", nrow(happiness_clean), "\n")
cat("Rows removed:",
    nrow(happiness) - nrow(happiness_clean), "\n")

# Check remaining missing values in main predictors
colSums(is.na(happiness_clean[main_predictors]))

# STEP 9: OUTLIER DETECTION USING IQR

# Select variables for the regression model
model_vars <- c("Life Ladder", main_predictors)

# Count outliers for each variable
outlier_count <- sapply(model_vars, function(v) {
  
  x <- happiness_clean[[v]]
  
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  
  lower <- Q1 - 1.5 * IQR(x)
  upper <- Q3 + 1.5 * IQR(x)
  
  sum(x < lower | x > upper)
})

# Display results
outlier_table <- data.frame(
  Variable = model_vars,
  Outliers = as.integer(outlier_count)
)

print(outlier_table, row.names = FALSE)



# STEP 10: COMPLETE OUTLIER TABLE

outlier_table <- data.frame()

for (v in model_vars) {
  
  x <- happiness_clean[[v]]
  
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  
  lower <- Q1 - 1.5 * IQR(x)
  upper <- Q3 + 1.5 * IQR(x)
  
  n_outliers <- sum(x < lower | x > upper)
  percent <- 100 * n_outliers / length(x)
  
  z_outliers <- sum(abs(scale(x)) > 3)
  
  outlier_table <- rbind(
    outlier_table,
    data.frame(
      Variable = v,
      Lower_Fence = round(lower, 3),
      Upper_Fence = round(upper, 3),
      IQR_Outliers = n_outliers,
      Percent_Flagged = round(percent, 1),
      Z_Score = z_outliers
    )
  )
}

print(outlier_table, row.names = FALSE)

# STEP 11: OUTLIER TREATMENT

happiness_final <- happiness_clean

winsor_vars <- c(
  "Social support",
  "Healthy life expectancy at birth",
  "Freedom to make life choices",
  "Generosity"
)

# Apply winsorization
for (v in winsor_vars) {
  
  x <- happiness_final[[v]]
  
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  
  lower <- Q1 - 1.5 * IQR(x)
  upper <- Q3 + 1.5 * IQR(x)
  
  happiness_final[[v]] <- pmax(
    lower, pmin(x, upper)
  )
}

# Flag corruption outliers without changing values
x <- happiness_final[["Perceptions of corruption"]]

lower <- quantile(x, 0.25) - 1.5 * IQR(x)
upper <- quantile(x, 0.75) + 1.5 * IQR(x)

happiness_final$Corruption_Outlier_Flag <-
  as.integer(x < lower | x > upper)

# Check how many values were changed
sapply(winsor_vars, function(v) {
  sum(happiness_final[[v]] != happiness_clean[[v]])
})

# Check flagged corruption values
sum(happiness_final$Corruption_Outlier_Flag)

# STEP 12: ENCODING AND SCALING CHECK

# Check data types of the six predictors
sapply(happiness_final[main_predictors], class)

# Check if all predictors are numeric
all(sapply(happiness_final[main_predictors], is.numeric))

# STEP 13: BEFORE AND AFTER COMPARISON

comparison_table <- data.frame(
  Measure = c(
    "Total observations",
    "Missing values in main predictors",
    "Complete observations",
    "Number of countries"
  ),
  
  Before = c(
    nrow(happiness),
    sum(is.na(happiness[main_predictors])),
    sum(complete.cases(happiness[main_predictors])),
    length(unique(happiness[["Country name"]]))
  ),
  
  After = c(
    nrow(happiness_final),
    sum(is.na(happiness_final[main_predictors])),
    sum(complete.cases(happiness_final[main_predictors])),
    length(unique(happiness_final[["Country name"]]))
  )
)

print(comparison_table, row.names = FALSE)
# STEP 14: SCALING AND NORMALISATION

# Keep the cleaned dataset unchanged
happiness_scaled <- happiness_final

# Calculate mean and SD for each predictor
scaling_table <- data.frame(
  Predictor = main_predictors,
  Mean = round(
    sapply(happiness_final[main_predictors], mean),
    4
  ),
  SD = round(
    sapply(happiness_final[main_predictors], sd),
    4
  ),
  row.names = NULL
)

# Apply Z-score standardisation
for (v in main_predictors) {
  
  new_name <- paste0(make.names(v), "_z")
  
  happiness_scaled[[new_name]] <-
    as.numeric(scale(happiness_final[[v]]))
}

# Display scaling parameters
print(scaling_table, row.names = FALSE)

# STEP 15: VARIABLE-LEVEL COMPARISON

vars <- c("Life Ladder", main_predictors)

# Function to calculate summary statistics
get_stats <- function(x) {
  
  y <- x[!is.na(x)]
  
  m <- mean(y)
  s <- sd(y)
  
  skew <- mean((y - m)^3) /
    (mean((y - m)^2)^(3/2))
  
  c(
    n = length(y),
    missing = sum(is.na(x)),
    mean = m,
    sd = s,
    min = min(y),
    max = max(y),
    skew = skew
  )
}

# Statistics before preprocessing
before <- t(sapply(vars, function(v) {
  get_stats(happiness[[v]])
}))

# Statistics after preprocessing
after <- t(sapply(vars, function(v) {
  get_stats(happiness_final[[v]])
}))

# Create comparison table
variable_comparison <- data.frame(
  Variable = vars,
  N = paste(before[, "n"], after[, "n"], sep = " / "),
  Missing = paste(before[, "missing"],
                  after[, "missing"], sep = " / "),
  Mean = paste(round(before[, "mean"], 3),
               round(after[, "mean"], 3), sep = " / "),
  SD = paste(round(before[, "sd"], 3),
             round(after[, "sd"], 3), sep = " / "),
  Min = paste(round(before[, "min"], 3),
              round(after[, "min"], 3), sep = " / "),
  Max = paste(round(before[, "max"], 3),
              round(after[, "max"], 3), sep = " / "),
  Skew = paste(round(before[, "skew"], 2),
               round(after[, "skew"], 2), sep = " / ")
)

print(variable_comparison, row.names = FALSE)
# STEP 16: BOXPLOTS BEFORE AND AFTER TREATMENT

plot_data <- list()
plot_labels <- c()

for (v in main_predictors) {
  
  # Use the same scale for fair comparison
  m <- mean(happiness_clean[[v]])
  s <- sd(happiness_clean[[v]])
  
  before_z <- (happiness_clean[[v]] - m) / s
  after_z <- (happiness_final[[v]] - m) / s
  
  plot_data <- c(plot_data, list(before_z, after_z))
  
  plot_labels <- c(
    plot_labels,
    paste(v, "- Before"),
    paste(v, "- After")
  )
}

# Save the figure as a PDF
pdf(file.path(output_dir, "Figure_2_Boxplots_Before_After.pdf"),
    width = 12, height = 8)

par(mar = c(5, 20, 4, 2))

boxplot(
  plot_data,
  names = plot_labels,
  horizontal = TRUE,
  las = 1,
  cex.axis = 0.7,
  col = rep(c("lightgray", "steelblue"), 6),
  main = "Predictors Before and After Outlier Treatment",
  xlab = "Standardised Value"
)

dev.off()
# STEP 17: HISTOGRAMS BEFORE AND AFTER PREPROCESSING

hist_vars <- c(
  "Generosity",
  "Perceptions of corruption",
  "Social support"
)

pdf(file.path(output_dir, "Figure_3_Histograms_Before_After.pdf"),
    width = 12, height = 8)

par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))

for (v in hist_vars) {
  
  hist(
    happiness[[v]],
    main = paste(v, "\nBefore (Raw)"),
    xlab = "",
    col = "steelblue",
    border = "white"
  )
  
  hist(
    happiness_final[[v]],
    main = paste(v, "\nAfter (Clean)"),
    xlab = "",
    col = "steelblue",
    border = "white"
  )
}

dev.off()

# STEP 18: MISSING VALUES BAR CHART

# Missing values in the six predictors
missing_counts <- colSums(
  is.na(happiness[main_predictors])
)

# Sort from smallest to largest
missing_counts <- sort(missing_counts)

# Calculate missing percentages
missing_pct <- missing_counts / nrow(happiness) * 100

# Save the chart
png(file.path(output_dir, "Figure_1_Missing_Values.png"),
    width = 1600, height = 900, res = 160)

par(mar = c(5, 19, 4, 3))

# Create horizontal bar chart
bars <- barplot(
  missing_pct,
  horiz = TRUE,
  names.arg = names(missing_counts),
  col = "steelblue",
  border = NA,
  las = 1,
  xlim = c(0, max(missing_pct) * 1.2),
  main = "Missing Values per Predictor",
  xlab = "% of rows missing (label = count)",
  cex.names = 0.85
)

# Show missing counts beside bars
text(
  x = missing_pct + 0.1,
  y = bars,
  labels = missing_counts,
  pos = 4
)

dev.off()

# STEP 19: EXPORT CLEANED DATASETS AND SUMMARY TABLES

# The cleaned data contain the six predictors in their original units,
# plus the 0/1 flag for corruption outliers.
write.csv(
  happiness_final,
  file.path(output_dir, "world_happiness_clean.csv"),
  row.names = FALSE
)

# Standardised copies of the six predictors have the suffix _z.
# Original unscaled variables and the Life Ladder target are preserved.
write.csv(
  happiness_scaled,
  file.path(output_dir, "world_happiness_scaled.csv"),
  row.names = FALSE
)

# Save tables used to document the preprocessing stage.
write.csv(missing_table,
          file.path(output_dir, "Table_4_Missing_Values.csv"),
          row.names = FALSE)
write.csv(interpolation_table,
          file.path(output_dir, "Table_5_Interpolation.csv"),
          row.names = FALSE)
write.csv(outlier_table,
          file.path(output_dir, "Table_6_Outlier_Detection.csv"),
          row.names = FALSE)
write.csv(scaling_table,
          file.path(output_dir, "Table_7_Scaling_Parameters.csv"),
          row.names = FALSE)
write.csv(comparison_table,
          file.path(output_dir, "Table_8_Dataset_Comparison.csv"),
          row.names = FALSE)
write.csv(variable_comparison,
          file.path(output_dir, "Table_9_Variable_Comparison.csv"),
          row.names = FALSE)

# STEP 20: FINAL CHECKS

# Ensure no missing values remain in the six regression predictors.
stopifnot(sum(is.na(happiness_final[main_predictors])) == 0)

cat("\n--- PHASE 1 SUMMARY ---\n")
cat("Original observations:", nrow(happiness), "\n")
cat("Final observations:", nrow(happiness_final), "\n")
cat("Original countries:", length(unique(happiness[["Country name"]])), "\n")
cat("Final countries:", length(unique(happiness_final[["Country name"]])), "\n")
cat("Interpolated predictor cells:", sum(interpolation_table$Filled), "\n")
cat("Remaining missing predictor cells:",
    sum(is.na(happiness_final[main_predictors])), "\n")
cat("Winsorised values:",
    sum(sapply(winsor_vars, function(v) {
      sum(happiness_final[[v]] != happiness_clean[[v]])
    })), "\n")
cat("Flagged corruption outliers:",
    sum(happiness_final$Corruption_Outlier_Flag), "\n")
cat("Outputs saved in:", normalizePath(output_dir), "\n")
