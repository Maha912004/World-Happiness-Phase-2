# =============================================================================
# 04_Phase2_MLR.R  -  Role 3: multiple linear regression (model building,
#                     selection and evaluation)
#                     Role 4: OLS assumption checks and model refinement
# ITS66804 Statistical Inference & Modeling - World Happiness Project
# Authors: Wong Chin Wen (0374047), Role 3 - sections 1-7, 8 and 9
#            (data split, scaling, candidate models, selection, evaluation,
#            coefficient plot, actual vs predicted plot)
#          Maha Abdullah Ahmed (0388264), Role 4 - sections 7b and 7c
#            (assumption tests, Cook's distance, refinement, diagnostic plots)
# Input : output/world_happiness_clean.csv (from 01_Phase1_Preprocessing.R)
# Output: output/phase2_mlr/ - Tables V-X, Figures 10-14, diagnostic plots
#         (Role4_Diagnostic_Plots.pdf) and the fitted models (.rds)
# Packages: car (VIF), lmtest (RESET, Durbin-Watson, Breusch-Pagan)
# =============================================================================

library(car)      # vif()

# Output folder for all regression tables, figures and models
output <- file.path("output", "phase2_mlr")
dir.create(output, recursive = TRUE, showWarnings = FALSE)

# 1. Import cleaned data
input_file <- if (file.exists(file.path("output", "world_happiness_clean.csv"))) {
  file.path("output", "world_happiness_clean.csv")
} else {
  "world_happiness_clean.csv"
}
data <- read.csv(input_file)
stopifnot(nrow(data) == 1744)
data <- data[, c("Country.name", "Life.Ladder", "Log.GDP.per.capita",
                 "Social.support", "Healthy.life.expectancy.at.birth",
                 "Freedom.to.make.life.choices", "Generosity", "Perceptions.of.corruption")]
names(data) <- c("Country", "Life_Ladder", "GDP", "Social_Support",
                 "Life_Expectancy", "Freedom", "Generosity", "Corruption")
stopifnot(all(complete.cases(data)))
country_data <- aggregate(. ~ Country, data = data, FUN = mean)
stopifnot(nrow(country_data) == 155)
print(dim(country_data))

# 2. Split countries into training (80%) and testing (20%)
set.seed(123)
train_index <- sample(1:nrow(country_data), 0.8 * nrow(country_data))
train <- country_data[train_index, ]
test <- country_data[-train_index, ]
train_raw <- train
cat("Training:", nrow(train), "Testing:", nrow(test), "\n")

# 3. Standardize predictors using training mean and SD only
predictors <- c("GDP", "Social_Support", "Life_Expectancy", "Freedom", "Generosity", "Corruption")
train_scaled <- scale(train[, predictors])
test[, predictors] <- scale(test[, predictors],
                            center = attr(train_scaled, "scaled:center"),
                            scale = attr(train_scaled, "scaled:scale"))
train[, predictors] <- as.data.frame(train_scaled)

# 4. Build three candidate models
model1 <- lm(Life_Ladder ~ GDP + Social_Support + Life_Expectancy +
               Freedom + Generosity + Corruption, data = train)
model2 <- update(model1, . ~ . - Life_Expectancy)
model3 <- update(model1, . ~ . - GDP)

# 5. Compare models
# Same five folds for every model. Raw predictors are sufficient for CV:
# unpenalized OLS with an intercept gives identical predictions after scaling.
set.seed(123)
fold <- sample(rep(1:5, length.out = nrow(train_raw)))

cv_rmse <- function(model) {
  predicted <- numeric(nrow(train_raw))
  for (k in 1:5) {
    fit <- lm(formula(model), data = train_raw[fold != k, ])
    predicted[fold == k] <- predict(fit, newdata = train_raw[fold == k, ])
  }
  sqrt(mean((train_raw$Life_Ladder - predicted)^2))
}

models <- list(Full_Model = model1, Without_Health = model2, Without_GDP = model3)
comparison <- data.frame(
  R2 = sapply(models, function(m) summary(m)$r.squared),
  Adjusted_R2 = sapply(models, function(m) summary(m)$adj.r.squared),
  AIC = sapply(models, AIC),
  Max_VIF = sapply(models, function(m) max(vif(m))),
  CV_RMSE = sapply(models, cv_rmse)
)
print(round(comparison, 4))
print(anova(model2, model1))
print(anova(model3, model1))
print(vif(model1))

# 6. Choose the model with lowest training CV RMSE
selected <- rownames(comparison)[which.min(comparison$CV_RMSE)]
final_model <- models[[selected]]
cat("Selected model:", selected, "\n")
print(summary(final_model))
coefficients <- cbind(coef(summary(final_model)), confint(final_model))
print(coefficients)
print(vif(final_model))

f <- summary(final_model)$fstatistic
model_fit <- data.frame(
  Model = selected, N = nobs(final_model),
  R2 = summary(final_model)$r.squared,
  Adjusted_R2 = summary(final_model)$adj.r.squared,
  F = unname(f[1]), df1 = unname(f[2]), df2 = unname(f[3]),
  F_p = pf(f[1], f[2], f[3], lower.tail = FALSE)
)
print(model_fit)

# 7. Evaluation
train_pred <- predict(final_model, newdata = train)
test_pred <- predict(final_model, newdata = test)
accuracy <- function(actual, predicted) {
  error <- actual - predicted
  c(R2 = 1 - sum(error^2) / sum((actual - mean(actual))^2),
    MSE = mean(error^2), RMSE = sqrt(mean(error^2)), MAE = mean(abs(error)))
}
results <- rbind(Training = accuracy(train$Life_Ladder, train_pred),
                 Testing = accuracy(test$Life_Ladder, test_pred),
                 Test_Baseline = accuracy(test$Life_Ladder,
                                          rep(mean(train$Life_Ladder), nrow(test))))
print(round(results, 4))
cat("RMSE reduction vs baseline (%):",
    round(100 * (1 - results["Testing", "RMSE"] /
                       results["Test_Baseline", "RMSE"]), 2), "\n")

# =============================================================================
# 7b. ROLE 4: ASSUMPTION CHECKING (initial six-predictor model)
# =============================================================================
library(lmtest)   # bptest(), dwtest(), resettest()

# (1) Linearity - visual: Residuals vs Fitted plot (saved below)
#     formal: Ramsey RESET test (H0: the linear form is adequate)
reset_initial <- resettest(final_model, power = 2:3, type = "fitted")
print(reset_initial)

# (2) Independence - one averaged observation per country, so no country
#     appears twice. Durbin-Watson as a formal check (rows are in
#     alphabetical order, so it only rules out order-related correlation).
print(dwtest(final_model))

# (3) Homoscedasticity - Scale-Location plot + Breusch-Pagan test
print(bptest(final_model))

# (4) Normality of residuals - Q-Q plot + Shapiro-Wilk test
print(shapiro.test(residuals(final_model)))

# (5) Multicollinearity - VIF and correlation matrix of the predictors
print(round(car::vif(final_model), 2))
predictor_data <- model.frame(final_model)[, -1, drop = FALSE]
print(round(cor(predictor_data), 2))

# Influential countries - Cook's distance
cooks <- cooks.distance(final_model)
cat("Largest Cook's distance:", round(max(cooks), 3), "-",
    train$Country[which.max(cooks)], "\n")
print(head(sort(round(cooks, 3), decreasing = TRUE), 5))

# =============================================================================
# 7c. MODEL REFINEMENT (linearity was violated: RESET p < .05)
# =============================================================================
# Try a squared term for each predictor in turn. Selection uses only the
# training data (5-fold CV RMSE, AIC); the test set is NOT used here.
refinement <- t(sapply(predictors, function(p) {
  m <- update(final_model, as.formula(paste0(". ~ . + I(", p, "^2)")))
  c(Squared_term_p = summary(m)$coefficients[paste0("I(", p, "^2)"), 4],
    RESET_p        = resettest(m, power = 2:3, type = "fitted")$p.value,
    Adjusted_R2    = summary(m)$adj.r.squared,
    AIC            = AIC(m),
    CV_RMSE        = cv_rmse(m))
}))
print(round(refinement, 4))

# Refined model: add Social support squared (fixes RESET, lowest CV RMSE)
refined_model <- update(final_model, . ~ . + I(Social_Support^2))
print(summary(refined_model))
refined_coefficients <- cbind(coef(summary(refined_model)), confint(refined_model))
print(round(refined_coefficients, 4))

# Re-check the assumptions on the refined model
print(resettest(refined_model, power = 2:3, type = "fitted"))
print(bptest(refined_model))
print(shapiro.test(residuals(refined_model)))
print(dwtest(refined_model))

# Initial vs refined model (test set used once, after the choice was made)
f_ref <- summary(refined_model)$fstatistic
refined_pred <- predict(refined_model, newdata = test)
model_refinement <- data.frame(
  Model       = c("Initial (6 predictors)", "Refined (+ Social support squared)"),
  Adjusted_R2 = c(summary(final_model)$adj.r.squared, summary(refined_model)$adj.r.squared),
  AIC         = c(AIC(final_model), AIC(refined_model)),
  CV_RMSE     = c(cv_rmse(final_model), cv_rmse(refined_model)),
  RESET_p     = c(reset_initial$p.value,
                  resettest(refined_model, power = 2:3, type = "fitted")$p.value),
  Test_RMSE   = c(accuracy(test$Life_Ladder, test_pred)["RMSE"],
                  accuracy(test$Life_Ladder, refined_pred)["RMSE"]),
  Test_R2     = c(accuracy(test$Life_Ladder, test_pred)["R2"],
                  accuracy(test$Life_Ladder, refined_pred)["R2"])
)
print(model_refinement, digits = 4)
cat("Refined model F(", f_ref[2], ",", f_ref[3], ") =", round(f_ref[1], 2), "\n")

# Diagnostic plots, one per page
pdf(file.path(output, "Role4_Diagnostic_Plots.pdf"), width = 8, height = 6)
plot(final_model, which = 1, sub.caption = "Initial model")
plot(final_model, which = 3, sub.caption = "Initial model")
plot(final_model, which = 2, sub.caption = "Initial model")
plot(final_model, which = 4, sub.caption = "Initial model")      # Cook's distance
plot(refined_model, which = 1, sub.caption = "Refined model")
plot(refined_model, which = 2, sub.caption = "Refined model")
dev.off()

# Figures 12-14 in the report: diagnostic plots of the initial model
png(file.path(output, "Figure_12_Residuals_vs_Fitted.png"), width = 1400, height = 1000, res = 160)
plot(final_model, which = 1)
dev.off()
png(file.path(output, "Figure_13_Scale_Location.png"), width = 1400, height = 1000, res = 160)
plot(final_model, which = 3)
dev.off()
png(file.path(output, "Figure_14_Normal_QQ.png"), width = 1400, height = 1000, res = 160)
plot(final_model, which = 2)
dev.off()

# 8. Coefficient plot with 95% Confidence intervals
coef_values <- coef(final_model)[-1]
ci <- confint(final_model)[-1, ]

predictor_labels <- c(
  "GDP" = "Log GDP per capita",
  "Social_Support" = "Social support",
  "Life_Expectancy" = "Healthy life expectancy",
  "Freedom" = "Freedom to make life choices",
  "Generosity" = "Generosity",
  "Corruption" = "Perceptions of corruption"
)

png(file.path(output, "Figure_10_Coefficients_CI.png"), width = 1400, height = 1000, res = 160)
dotchart(
  coef_values,
  labels = predictor_labels[names(coef_values)],
  xlim = range(ci),
  xlab = "Regression Coefficient",
  pch = 19,
  color = "steelblue",
  cex = 0.85
)

segments(
  ci[, 1], 1:length(coef_values),
  ci[, 2], 1:length(coef_values),
  col = "steelblue",
  lwd = 2
)

abline(v = 0, lty = 2, col = "red")
dev.off()

# 9. Actual versus Predicted plot (Figure 11)
png(file.path(output, "Figure_11_Actual_vs_Predicted.png"), width = 1400, height = 1000, res = 160)
par(mar = c(5, 5, 4, 2))

plot(
  test$Life_Ladder, test_pred,
  xlab = "Actual Life Ladder",
  ylab = "Predicted Life Ladder",
  pch = 19,
  col = "steelblue",
  xlim = c(3, 8),
  ylim = c(3, 8),
  asp = 1
)

abline(0, 1, col = "red", lty = 2, lwd = 2)
dev.off()


# Export the model and report results in a folder
write.csv(comparison, file.path(output, "Model_Comparison.csv"))
write.csv(coefficients, file.path(output, "Regression_Coefficients.csv"))
write.csv(model_fit, file.path(output, "Model_Fit.csv"), row.names = FALSE)
write.csv(results, file.path(output, "Prediction_Accuracy.csv"))
write.csv(data.frame(Country = test$Country, Actual = test$Life_Ladder,
                     Predicted = test_pred, Residual = test$Life_Ladder - test_pred),
          file.path(output, "Test_Predictions.csv"), row.names = FALSE)
write.csv(data.frame(Predictor = predictors,
                     Mean = attr(train_scaled, "scaled:center"),
                     SD = attr(train_scaled, "scaled:scale")),
          file.path(output, "Scaling_Parameters.csv"), row.names = FALSE)
write.csv(data.frame(Country = country_data$Country,
                     Set = ifelse(seq_len(nrow(country_data)) %in% train_index,
                                  "Training", "Testing")),
          file.path(output, "Data_Split.csv"), row.names = FALSE)
saveRDS(final_model, file.path(output, "Final_MLR_Model.rds"))
write.csv(refinement, file.path(output, "Refinement_Squared_Terms.csv"))
write.csv(refined_coefficients, file.path(output, "Refined_Model_Coefficients.csv"))
write.csv(model_refinement, file.path(output, "Initial_vs_Refined_Model.csv"), row.names = FALSE)
saveRDS(refined_model, file.path(output, "Refined_MLR_Model.rds"))



