World Happiness Project - Phase 2 (ITS66804 Statistical Inference & Modeling)
Group code submission

HOW TO RUN
1. Keep all files in this folder together.
2. Open R or RStudio and set this folder as the working directory
   (Session > Set Working Directory > To Source File Location, or setwd("path/to/folder")).
3. Run:  source("00_Run_All.R")
   This installs tidyverse, car and lmtest if they are missing, then runs scripts 01-04 in order.
   All figures and tables are written to the "output" folder. Random seeds are fixed
   (set.seed(123)), so every run gives the same results.

FILES
00_Run_All.R                Runs scripts 01-04 in order (Tulin Abdullah M. Farasani, Role 5)
01_Phase1_Preprocessing.R   Cleaning and preprocessing: 1,949 raw -> 1,744 complete observations (all members, Phase 1)
02_Phase2_EDA.R             Region merge, country means, Table I, Figures 1-5 (Dinesh Devaendran, Role 1)
03_Phase2_Inference.R       CLT simulation, confidence intervals, hypothesis tests, Tables II-IV, Figures 6-9 (Jenelle Lee Chai Ern, Role 2)
04_Phase2_MLR.R             Model building, selection and evaluation, Tables V-VIII, Figures 10-11 (Wong Chin Wen, Role 3);
                            assumption checks and model refinement, Tables IX-X, Figures 12-14 (Maha Abdullah Ahmed, Role 4)
world-happiness-report.csv       World Happiness Report panel data, 2005-2020 (Kaggle; Singh, 2021)
world-happiness-report-2021.csv  WHR 2021 file, used only for the regional classifications

RESULTS (already included in the "output" folder; running 00_Run_All.R recreates them)
output/                    Phase 1: cleaned data (world_happiness_clean.csv, world_happiness_scaled.csv), Tables 4-9, Phase 1 figures
output/phase2_eda/         Table I, Figures 1-5, country-level dataset (155 countries), correlations, regional summary
output/phase2_inference/   Tables II-IV (CLT simulation, confidence intervals, hypothesis tests), Figures 6-9
output/phase2_mlr/         Data_Split, Scaling_Parameters, Model_Comparison (Table V), Model_Fit (Table VI),
                           Regression_Coefficients (Table VII), Prediction_Accuracy (Table VIII), Test_Predictions,
                           Refinement_Squared_Terms (Table IX), Refined_Model_Coefficients (Table X),
                           Initial_vs_Refined_Model, Final_MLR_Model.rds, Refined_MLR_Model.rds,
                           Figures 10-14 and Role4_Diagnostic_Plots.pdf
R_console_output.txt       Everything R printed when 00_Run_All.R was run (model summaries, test results)
