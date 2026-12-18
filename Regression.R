 #Package loading
packages <- c("dplyr", "ggplot2", "car", "lmtest")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
  library(p, character.only = TRUE)
}

#   Load data
diamonds <- read.csv("C:/Users/MIT/Downloads/diamonds.csv/diamonds.csv")

# Data cleaning
# Remove exact duplicate observations
diamonds <- diamonds %>%
  distinct()

# Remove observations with invalid physical dimensions
diamonds <- diamonds %>%
  filter(x > 0, y > 0, z > 0)

# Remove any remaining missing or non-finite observations
diamonds <- diamonds %>%
  filter(
    complete.cases(.),
    is.finite(price),
    price > 0
  )

# Create log response
diamonds$log_price <- log(diamonds$price)

# Convert categorical variables into factors
diamonds$cut <- factor(diamonds$cut)
diamonds$color <- factor(diamonds$color)
diamonds$clarity <- factor(diamonds$clarity)

 

# Train-test split (80:20)
set.seed(123)

n <- nrow(diamonds)
train_index <- sample(seq_len(n), size = floor(0.8 * n))

train_data <- diamonds[train_index, ]
test_data  <- diamonds[-train_index, ]
 

#   Fit OLS regression using training data
ols_model <- lm(
  log_price ~ carat + depth + table +
    x + y + z + cut + color + clarity,
  data = train_data
)

# Model summary
summary(ols_model)

# Check for aliased coefficients
alias(ols_model)
library(lmtest)

bptest(ols_model) 
library(lmtest)
library(sandwich)

# Conventional OLS inference
coeftest(ols_model)

# Heteroscedasticity-robust inference
coeftest(ols_model, vcov = vcovHC(ols_model, type = "HC3"))
 
# Prediction on test data
test_predictions <- predict(
  ols_model,
  newdata = test_data
)

actual <- test_data$log_price

#  Test-set performance metrics
RMSE <- sqrt(mean((actual - test_predictions)^2))
MAE  <- mean(abs(actual - test_predictions))

R2_test <- 1 -
  sum((actual - test_predictions)^2) /
  sum((actual - mean(actual))^2)

performance <- data.frame(
  Model = "OLS",
  RMSE = RMSE,
  MAE = MAE,
  R_squared = R2_test
)

print(performance)

 
 
 

# Training residuals
residuals_ols <- residuals(ols_model)
fitted_ols <- fitted(ols_model)

diagnostic_data <- data.frame(
  Fitted = fitted_ols,
  Residuals = residuals_ols,
  Standardized_Residuals = rstandard(ols_model)
)

# Residuals vs fitted values
p1 <- ggplot(diagnostic_data,
             aes(x = Fitted, y = Residuals)) +
  geom_point(alpha = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE) +
  labs(
    title = "Residuals vs Fitted Values",
    x = "Fitted values",
    y = "Residuals"
  ) +
  theme_minimal()

print(p1)
 

#   Normal Q-Q plot
p2 <- ggplot(diagnostic_data,
             aes(sample = Standardized_Residuals)) +
  stat_qq(alpha = 0.3) +
  stat_qq_line() +
  labs(title = "Normal Q-Q Plot") +
  theme_minimal()

print(p2)
 

# Scale-location plot
p3 <- ggplot(diagnostic_data,
             aes(x = Fitted,
                 y = sqrt(abs(Standardized_Residuals)))) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess", se = FALSE) +
  labs(
    title = "Scale-Location Plot",
    x = "Fitted values",
    y = "Square root of absolute standardized residuals"
  ) +
  theme_minimal()

print(p3)

 

 
# Breusch-Pagan test for heteroscedasticity
bp_result <- bptest(ols_model)

print(bp_result)

 
#   MULTICOLLINEARITY: VIF
 

vif_result <- car::vif(ols_model)

print(vif_result)

# Convert GVIF output into a readable table
if (is.matrix(vif_result)) {
  
  vif_table <- data.frame(
    Variable = rownames(vif_result),
    GVIF = vif_result[, "GVIF"],
    Df = vif_result[, "Df"],
    Adjusted_VIF =
      vif_result[, "GVIF"]^(1 / (2 * vif_result[, "Df"]))
  )
  
} else {
  
  vif_table <- data.frame(
    Variable = names(vif_result),
    VIF = as.numeric(vif_result)
  )
  
}

print(vif_table)
#Ridge


#  Standardize numerical predictors
 

numeric_vars <- c("carat", "depth", "table", "x", "y", "z")

train_means <- sapply(train_data[numeric_vars], mean)
train_sds   <- sapply(train_data[numeric_vars], sd)

for (v in numeric_vars) {
  train_data[[paste0(v, "_std")]] <-
    (train_data[[v]] - train_means[v]) / train_sds[v]
  
  test_data[[paste0(v, "_std")]] <-
    (test_data[[v]] - train_means[v]) / train_sds[v]
}

#  Construct design matrices
# Treatment coding for categorical variables.
# Intercept is excluded from the penalty.

ridge_formula <- log_price ~
  carat_std + depth_std + table_std +
  x_std + y_std + z_std +
  cut + color + clarity

X_train <- model.matrix(ridge_formula, data = train_data)[, -1]
X_test  <- model.matrix(ridge_formula, data = test_data)[, -1]

y_train <- train_data$log_price
y_test  <- test_data$log_price

 
stopifnot(identical(colnames(X_train), colnames(X_test)))

# Cross-validation to select lambda
set.seed(123)

ridge_cv <- cv.glmnet(
  x = X_train,
  y = y_train,
  alpha = 0,
  family = "gaussian",
  standardize = FALSE,
  intercept = TRUE,
  nfolds = 10,
  type.measure = "mse"
)

# Optimal lambda values
lambda_min <- ridge_cv$lambda.min
lambda_1se <- ridge_cv$lambda.1se
 

 
plot(ridge_cv,
     main = "Ridge Regression: Cross-validation")

dev.off()

#   Fit final Ridge model using lambda.min
ridge_model <- glmnet(
  x = X_train,
  y = y_train,
  alpha = 0,
  lambda = lambda_min,
  family = "gaussian",
  standardize = FALSE,
  intercept = TRUE
)

#  Predict on test data
ridge_predictions <- as.numeric(
  predict(ridge_model, newx = X_test)
)

#  Test-set performance
RMSE <- sqrt(mean((y_test - ridge_predictions)^2))
MAE  <- mean(abs(y_test - ridge_predictions))

R2_test <- 1 -
  sum((y_test - ridge_predictions)^2) /
  sum((y_test - mean(y_test))^2)

ridge_performance <- data.frame(
  Model = "Ridge",
  Lambda = lambda_min,
  RMSE = RMSE,
  MAE = MAE,
  R_squared = R2_test
)

print(ridge_performance)
 

#   Extract Ridge coefficients
ridge_coefficients <- as.matrix(
  coef(ridge_model)
)

print(ridge_coefficients)

 

#  Compare OLS and Ridge coefficients
 

# OLS predictions on the test set
ols_predictions <- predict(
  ols_model,
  newdata = test_data
)

# Ridge predictions already obtained
# ridge_predictions

# Test-set performance function
get_metrics <- function(actual, predicted) {
  
  c(
    RMSE = sqrt(mean((actual - predicted)^2)),
    MAE = mean(abs(actual - predicted)),
    R2 = 1 - sum((actual - predicted)^2) /
      sum((actual - mean(actual))^2)
  )
}

# Compare both models
comparison <- rbind(
  OLS = get_metrics(y_test, ols_predictions),
  Ridge = get_metrics(y_test, ridge_predictions)
)

print(comparison)

 
# c 10-fold cross-validation for Lasso
 

cv_lasso <- cv.glmnet(
  x = x_train,
  y = y_train,
  alpha = 1,
  nfolds = 10,
  standardize = FALSE,
  intercept = TRUE
)

#  Optimal lambda
  
   

# Plot cross-validation results(Extra not added to report)
plot(cv_lasso)
title("Cross-validation for Lasso Regression")

#  Fit predictions on test data
lasso_predictions <- predict(
  cv_lasso,
  newx = x_test,
  s = "lambda.min"
)

lasso_predictions <- as.numeric(lasso_predictions)

#   Calculate performance metrics
RMSE <- sqrt(mean((y_test - lasso_predictions)^2))

MAE <- mean(abs(y_test - lasso_predictions))

R2 <- 1 -
  sum((y_test - lasso_predictions)^2) /
  sum((y_test - mean(y_test))^2)

lasso_results <- data.frame(
  Model = "Lasso",
  RMSE = RMSE,
  MAE = MAE,
  R2 = R2
)

print(lasso_results)
# Extract coefficients
lasso_coef <- as.matrix(
  coef(cv_lasso, s = "lambda.min")
)

# Create coefficient table
lasso_table <- data.frame(
  Variable = rownames(lasso_coef),
  Coefficient = as.numeric(lasso_coef[, 1])
)

# Identify selected and removed variables
lasso_table$Status <- ifelse(
  lasso_table$Coefficient == 0,
  "Removed",
  "Selected"
)

print(lasso_table)

 
#   Examine Lasso coefficients
lasso_coefficients <- as.matrix(
  coef(cv_lasso, s = "lambda.min")
)

print(lasso_coefficients)

#  Count selected predictors
nonzero_coefficients <- sum(
  lasso_coefficients[-1, 1] != 0
)

total_predictors <- ncol(x_train)

cat("Total predictors:", total_predictors, "\n")
cat("Selected predictors:", nonzero_coefficients, "\n")
cat("Predictors removed:",
    total_predictors - nonzero_coefficients, "\n")

 
# Extract coefficients
lasso_coef <- as.matrix(
  coef(cv_lasso, s = "lambda.min")
)

# Create coefficient table
lasso_table <- data.frame(
  Variable = rownames(lasso_coef),
  Coefficient = as.numeric(lasso_coef[, 1])
)

# Identify selected and removed variables
lasso_table$Status <- ifelse(
  lasso_table$Coefficient == 0,
  "Removed",
  "Selected"
)

print(lasso_table)
 
# Predictions using lambda.1se
lasso_pred_1se <- predict(
  cv_lasso,
  newx = x_test,
  s = "lambda.1se"
)

lasso_pred_1se <- as.numeric(lasso_pred_1se)

# Performance
rmse_1se <- sqrt(mean((y_test - lasso_pred_1se)^2))

mae_1se <- mean(abs(y_test - lasso_pred_1se))

r2_1se <- 1 -
  sum((y_test - lasso_pred_1se)^2) /
  sum((y_test - mean(y_test))^2)

 
# Number of selected predictors
coef_1se <- as.matrix(
  coef(cv_lasso, s = "lambda.1se")
)
 

 

 