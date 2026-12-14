# =============================================================================
# 00_Run_All.R  -  reproduces every table and figure in the report
# ITS66804 Statistical Inference & Modeling - World Happiness Project
# Author: Tulin Abdullah M. Farasani (0388674), Role 5 - report lead
#
# How to use
#   1. Put this file, scripts 01-04 and the two data files
#      (world-happiness-report.csv and world-happiness-report-2021.csv)
#      in one folder.
#   2. Make that folder the working directory, e.g. setwd("path/to/folder"),
#      or open it as an RStudio project.
#   3. Run: source("00_Run_All.R")
#
# Pipeline (each script can also be run on its own, in this order)
#   01_Phase1_Preprocessing.R  raw data -> output/world_happiness_clean.csv
#   02_Phase2_EDA.R            Table I, Figures 1-5          (Section III)
#   03_Phase2_Inference.R      Tables II-IV, Figures 6-9     (Section IV)
#   04_Phase2_MLR.R            Tables V-X, Figures 10-14     (Section V)
#
# Packages: tidyverse (02), car and lmtest (04); 01 and 03 use base R only.
# Random seeds are fixed inside the scripts (set.seed(123)), so the results
# are identical on every run. All outputs are written to the "output" folder.
# =============================================================================

required <- c("tidyverse", "car", "lmtest")
missing <- required[!required %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

scripts <- c("01_Phase1_Preprocessing.R", "02_Phase2_EDA.R",
             "03_Phase2_Inference.R", "04_Phase2_MLR.R")

for (s in scripts) {
  cat("\n\n==================== Running", s, "====================\n")
  source(s, local = new.env())   # separate environment for each script
}

cat("\nAll scripts finished. Outputs are in:", normalizePath("output"), "\n")
print(sessionInfo())
