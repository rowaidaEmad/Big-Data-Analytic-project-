# ==============================================================
# 4_model.R  -  Machine Learning: Predict Hourly Bike Rentals (cnt)
# Input : results/bike_cleaned.csv  (made by 1_data_preparation.R)
# Output: results/4_*.csv + charts/F13-F15
# Style : Clean base R + rpart + ggplot2 (consistent with course labs)
# ==============================================================

library(e1071)    # SVM (from Lab 7)
library(rpart)    # CART Regression Tree
library(ggplot2)  # Charts


# ==============================================================
# STEP 1: Load Prepared Data, Feature Selection & Train/Val/Test Split
# ==============================================================

# 1a. Load cleaned dataset from Step 1 (1_data_preparation.R)
data <- read.csv("results/bike_cleaned.csv")
data$dteday <- as.Date(data$dteday)

cat("Loaded results/bike_cleaned.csv:", nrow(data), "rows x", ncol(data), "columns\n")
stopifnot(sum(is.na(data)) == 0)

# 1b. Feature Selection & Preventing Data Leakage
# Target variable:
#   cnt (total hourly bike rentals)
#
# Selected predictors (9):
#   Categorical (factors): hr, mnth, yr, weekday, holiday, weathersit
#   Numeric              : temp, hum, windspeed
#
# Excluded columns (and why):
#   - casual, registered : Exact target leakage (cnt = casual + registered)
#   - instant, dteday    : Row ID and calendar date (identifiers, not generalizable features)
#   - atemp              : Near-perfect multicollinearity with temp (r ~ 0.99)
#   - workingday         : Exact collinearity with weekday + holiday
#   - season             : Redundant with finer-grained mnth (causes collinearity in lm)
#   - *_label, day_type, time_period, time_period_code : Readable/derived duplicates for EDA

# Pool rare weathersit == 4 (only 3 rows in the entire dataset) into category 3 (Rain/Snow)
# so no unseen factor level can occur during prediction.
n_weather4 <- sum(data$weathersit == 4)
data$weathersit <- ifelse(data$weathersit == 4, 3, data$weathersit)

# Convert categorical variables stored as integers into R factors
data$hr         <- factor(data$hr, levels = 0:23)
data$mnth       <- factor(data$mnth, levels = 1:12)
data$yr         <- factor(data$yr, levels = c(0, 1))
data$weekday    <- factor(data$weekday, levels = 0:6)
data$holiday    <- factor(data$holiday, levels = c(0, 1))
data$weathersit <- factor(data$weathersit, levels = c(1, 2, 3),
                          labels = c("Clear", "Mist", "Rain_Snow"))

predictors <- c("hr", "mnth", "yr", "weekday", "holiday", "weathersit",
                "temp", "hum", "windspeed")
forbidden  <- c("casual", "registered", "instant", "dteday",
                "atemp", "workingday", "season")

# Programmatic anti-leakage check
stopifnot(!any(forbidden %in% predictors))

# Modeling formula shared by Linear Regression and CART Regression Tree
model_formula <- cnt ~ hr + mnth + yr + weekday + holiday + weathersit + temp + hum + windspeed


# 1c. Random 70% Training / 15% Validation / 15% Testing Split
# Using a fixed seed for full reproducibility.
set.seed(484)
n <- nrow(data)
shuffled_idx <- sample(n)

n_train <- round(0.70 * n)
n_val   <- round(0.15 * n)

train_idx <- shuffled_idx[1:n_train]
val_idx   <- shuffled_idx[(n_train + 1):(n_train + n_val)]
test_idx  <- shuffled_idx[(n_train + n_val + 1):n]

train <- data[train_idx, ]
val   <- data[val_idx, ]
test  <- data[test_idx, ]

# 1d. Split Integrity & Leakage Verification Checks (Evidence for S06)
overlap_tv <- length(intersect(train$instant, val$instant))
overlap_tt <- length(intersect(train$instant, test$instant))
overlap_vt <- length(intersect(val$instant, test$instant))
rows_ok    <- (nrow(train) + nrow(val) + nrow(test)) == nrow(data)

# Verify all factor levels seen in Val and Test exist in Training
factor_cols <- c("hr", "mnth", "yr", "weekday", "holiday", "weathersit")
levels_ok <- all(sapply(factor_cols, function(col) {
  all(val[[col]] %in% unique(train[[col]])) &&
    all(test[[col]] %in% unique(train[[col]]))
}))

# Verify temp vs atemp correlation strictly on Training set (zero test peeking)
cor_temp_atemp_train <- round(cor(train$temp, train$atemp), 4)

stopifnot(overlap_tv == 0, overlap_tt == 0, overlap_vt == 0, rows_ok, levels_ok)

# Build and print split summary table
split_summary <- data.frame(
  Partition = c("Training (Learning Set)", "Validation (Model Selection)",
                "Testing (Final Evaluation)", "Full Dataset"),
  Rows      = c(nrow(train), nrow(val), nrow(test), nrow(data)),
  Percent   = round(100 * c(nrow(train), nrow(val), nrow(test), nrow(data)) / nrow(data), 2),
  Mean_cnt  = round(c(mean(train$cnt), mean(val$cnt), mean(test$cnt), mean(data$cnt)), 2),
  SD_cnt    = round(c(sd(train$cnt), sd(val$cnt), sd(test$cnt), sd(data$cnt)), 2)
)

cat("\n================ STEP 1: SPLIT & LEAKAGE CHECKS (S06) ================\n")
print(split_summary, row.names = FALSE)
cat("----------------------------------------------------------------------\n")
cat("Overlap (Train/Val, Train/Test, Val/Test) :", overlap_tv, "/", overlap_tt, "/", overlap_vt, "(PASS)\n")
cat("Row conservation                          :", nrow(train), "+", nrow(val), "+", nrow(test), "=", nrow(data), "(PASS)\n")
cat("Factor level coverage in Training         :", levels_ok, "(PASS)\n")
cat("Leakage check (casual/registered excluded):", !any(forbidden %in% predictors), "(PASS)\n")
cat("Training-only cor(temp, atemp)            :", cor_temp_atemp_train, "(justifies dropping atemp)\n")
cat("Rare weathersit == 4 rows pooled into 3   :", n_weather4, "rows\n")
cat("Predictors used (9)                       :", paste(predictors, collapse = ", "), "\n")
cat("======================================================================\n")

# Save split summary table
dir.create("results", showWarnings = FALSE)
write.csv(split_summary, "results/4_train_val_test_split.csv", row.names = FALSE)


# ==============================================================
# STEP 2: Evaluation Metrics & Model 1 (Historical Hourly Mean Baseline)
# ==============================================================

# 2a. Evaluation helper returning all 4 required regression metrics:
#   MAE  = Mean Absolute Error (average error size in bikes/hour)
#   MSE  = Mean Squared Error  (squared error; penalizes large mistakes)
#   RMSE = Root Mean Squared Error (in bikes/hour; sensitive to big errors)
#   R2   = Coefficient of Determination (share of variance explained; 1 = perfect)
evaluate <- function(actual, predicted) {
  errors <- actual - predicted
  mae  <- mean(abs(errors))
  mse  <- mean(errors^2)
  rmse <- sqrt(mse)
  r2   <- 1 - sum(errors^2) / sum((actual - mean(actual))^2)
  c(MAE = mae, MSE = mse, RMSE = rmse, R2 = r2)
}

# 2b. Model 1: Historical Hourly Mean Baseline
# Learn the average rentals per hour of day (0-23) strictly from the TRAINING set.
hourly_means <- aggregate(cnt ~ hr, data = train, FUN = mean)
names(hourly_means)[2] <- "mean_cnt"

# Helper to predict by matching each row's hour to its training hourly mean
predict_hourly_baseline <- function(new_data, lookup_table) {
  idx <- match(new_data$hr, lookup_table$hr)
  lookup_table$mean_cnt[idx]
}

# Generate predictions on Training and Validation sets (Test stays untouched until Step 5)
base_train_pred <- predict_hourly_baseline(train, hourly_means)
base_val_pred   <- predict_hourly_baseline(val, hourly_means)

# Evaluate Baseline on Training and Validation
base_train_metrics <- evaluate(train$cnt, base_train_pred)
base_val_metrics   <- evaluate(val$cnt, base_val_pred)

baseline_summary <- rbind(
  Training   = round(base_train_metrics, 3),
  Validation = round(base_val_metrics, 3)
)

cat("\n================ STEP 2: MODEL 1 - HOURLY MEAN BASELINE ================\n")
cat("Lowest demand hour (train) :", as.character(hourly_means$hr[which.min(hourly_means$mean_cnt)]),
    "-> avg", round(min(hourly_means$mean_cnt), 2), "bikes/hr\n")
cat("Peak demand hour (train)   :", as.character(hourly_means$hr[which.max(hourly_means$mean_cnt)]),
    "-> avg", round(max(hourly_means$mean_cnt), 2), "bikes/hr\n\n")
print(baseline_summary)
cat("========================================================================\n")


# ==============================================================
# STEP 3: Model 2 - Multiple Linear Regression (lm)
# ==============================================================

# 3a. Fit Multiple Linear Regression strictly on the TRAINING set
# R automatically creates dummy (0/1) variables for every factor column.
lm_model <- lm(model_formula, data = train)

# Check that no coefficients are NA (confirms no exact multicollinearity)
stopifnot(!any(is.na(coef(lm_model))))

# 3b. Predict on Training and Validation sets
# Linear regression can predict negative values during very low-demand hours;
# since bike counts cannot be negative, we clip negative predictions to 0.
lm_train_raw <- predict(lm_model, newdata = train)
lm_val_raw   <- predict(lm_model, newdata = val)

lm_train_neg <- sum(lm_train_raw < 0)
lm_val_neg   <- sum(lm_val_raw < 0)

lm_train_pred <- ifelse(lm_train_raw < 0, 0, lm_train_raw)
lm_val_pred   <- ifelse(lm_val_raw < 0, 0, lm_val_raw)

# 3c. Evaluate on Training and Validation
lm_train_metrics <- evaluate(train$cnt, lm_train_pred)
lm_val_metrics   <- evaluate(val$cnt, lm_val_pred)

lm_summary <- rbind(
  Training   = round(lm_train_metrics, 3),
  Validation = round(lm_val_metrics, 3)
)

# Improvement over Baseline on Validation RMSE
lm_val_rmse_gain <- round(100 * (base_val_metrics["RMSE"] - lm_val_metrics["RMSE"]) /
                            base_val_metrics["RMSE"], 2)

cat("\n================ STEP 3: MODEL 2 - MULTIPLE LINEAR REGRESSION ==========\n")
cat("Training Adjusted R2 (raw lm) :", round(summary(lm_model)$adj.r.squared, 4), "\n")
cat("All coefficients finite (no multicollinearity):", !any(is.na(coef(lm_model))), "(PASS)\n")
cat("Negative predictions clipped to 0 -> Train:", lm_train_neg,
    "| Val:", lm_val_neg, sprintf("(%.1f%% of val)\n\n", 100 * lm_val_neg / nrow(val)))
print(lm_summary)
cat("\nValidation RMSE improvement vs Baseline:", lm_val_rmse_gain, "%\n")

# Highlight key interpretable coefficients for report & oral defense
coef_table <- as.data.frame(summary(lm_model)$coefficients)
coef_table <- data.frame(
  Term      = rownames(coef_table),
  Estimate  = round(coef_table[, 1], 3),
  Std_Error = round(coef_table[, 2], 3),
  t_value   = round(coef_table[, 3], 3),
  p_value   = signif(coef_table[, 4], 3),
  row.names = NULL
)
key_terms <- c("(Intercept)", "yr1", "temp", "hum", "windspeed",
               "weathersitMist", "weathersitRain_Snow", "holiday1", "hr8", "hr17")
cat("\nSelected interpretable coefficients:\n")
print(coef_table[coef_table$Term %in% key_terms, ], row.names = FALSE)
cat("========================================================================\n")

# Save full coefficient table for the report
write.csv(coef_table, "results/4_lm_coefficients.csv", row.names = FALSE)


# ==============================================================
# STEP 4: Model 3 - CART Regression Tree (rpart) & Validation Tuning
# ==============================================================

# Why CART Regression Tree (method = "anova"):
#   - Predicts continuous counts (unlike classification trees such as ID3 / ctree)
#   - Automatically captures non-linearities and interactions (e.g., hr x weekday)
#   - Leaf predictions are averages of training counts -> never negative
#
# Hyperparameter tuning strictly on the VALIDATION set (Test stays untouched):
#   - cp       : complexity parameter (minimum R2 gain required for a split)
#   - maxdepth : maximum depth of the tree

grid <- expand.grid(
  cp       = c(0.0002, 0.0005, 0.001, 0.002, 0.005, 0.01),
  maxdepth = c(6, 10, 15, 20)
)

tuning_results <- data.frame(
  cp         = grid$cp,
  maxdepth   = grid$maxdepth,
  Leaves     = NA,
  Train_RMSE = NA,
  Val_MAE    = NA,
  Val_MSE    = NA,
  Val_RMSE   = NA,
  Val_R2     = NA
)

for (i in 1:nrow(grid)) {
  ctrl <- rpart.control(cp = grid$cp[i], maxdepth = grid$maxdepth[i],
                        minsplit = 20, xval = 0)
  cand_tree <- rpart(model_formula, data = train, method = "anova", control = ctrl)

  cand_train_pred <- predict(cand_tree, newdata = train)
  cand_val_pred   <- predict(cand_tree, newdata = val)

  tr_m <- evaluate(train$cnt, cand_train_pred)
  va_m <- evaluate(val$cnt, cand_val_pred)

  tuning_results$Leaves[i]     <- sum(cand_tree$frame$var == "<leaf>")
  tuning_results$Train_RMSE[i] <- round(tr_m["RMSE"], 3)
  tuning_results$Val_MAE[i]    <- round(va_m["MAE"], 3)
  tuning_results$Val_MSE[i]    <- round(va_m["MSE"], 3)
  tuning_results$Val_RMSE[i]   <- round(va_m["RMSE"], 3)
  tuning_results$Val_R2[i]     <- round(va_m["R2"], 4)
}

# Sort candidates by lowest Validation RMSE (best generalization)
tuning_results <- tuning_results[order(tuning_results$Val_RMSE), ]
rownames(tuning_results) <- NULL

# Select best hyperparameters and build the winning tree on Training
best_cp       <- tuning_results$cp[1]
best_maxdepth <- tuning_results$maxdepth[1]

best_ctrl <- rpart.control(cp = best_cp, maxdepth = best_maxdepth,
                           minsplit = 20, xval = 0)
tree_model <- rpart(model_formula, data = train, method = "anova", control = best_ctrl)

tree_train_pred <- predict(tree_model, newdata = train)
tree_val_pred   <- predict(tree_model, newdata = val)

tree_train_metrics <- evaluate(train$cnt, tree_train_pred)
tree_val_metrics   <- evaluate(val$cnt, tree_val_pred)

# Validation comparison across all 3 models (selection frozen before Test)
val_comparison <- rbind(
  Baseline_Hourly_Mean = round(base_val_metrics, 3),
  Multiple_Linear_Reg  = round(lm_val_metrics, 3),
  CART_Regression_Tree = round(tree_val_metrics, 3)
)

cat("\n================ STEP 4: CART REGRESSION TREE TUNING ===================\n")
cat("Top 10 hyperparameter configurations (sorted by Validation RMSE):\n")
print(head(tuning_results, 10), row.names = FALSE)
cat("\nSelected best tree: cp =", best_cp, "| maxdepth =", best_maxdepth,
    "| terminal leaves =", sum(tree_model$frame$var == "<leaf>"), "\n")
cat("Negative predictions from CART tree -> Val:", sum(tree_val_pred < 0), "\n\n")

cat("Validation Set Comparison (All 3 Models - Winner Selected Here):\n")
print(val_comparison)

cat("\nCART Variable Importance (relative %):\n")
var_imp <- round(100 * tree_model$variable.importance / sum(tree_model$variable.importance), 2)
print(var_imp)
cat("========================================================================\n")

# Save full hyperparameter tuning grid for the report
write.csv(tuning_results, "results/4_tree_tuning.csv", row.names = FALSE)


# ==============================================================
# STEP 4B: Model 4 - Support Vector Regression (SVM, Lab 7 e1071)
# ==============================================================

# Why Radial SVM (from Lab 7: library(e1071), kernel = "radial"):
#   - Maps non-linear relationships into a higher-dimensional feature space
#   - When the target (cnt) is numeric, e1071::svm() automatically performs
#     epsilon-Support Vector Regression (SVR)
#   - Tune the regularization cost parameter (C) on the Validation set

svm_costs <- c(1, 5, 10)
svm_tuning <- data.frame(
  cost       = svm_costs,
  Train_RMSE = NA,
  Val_MAE    = NA,
  Val_MSE    = NA,
  Val_RMSE   = NA,
  Val_R2     = NA
)

svm_models <- list()
for (i in 1:length(svm_costs)) {
  c_val <- svm_costs[i]
  cand_svm <- svm(model_formula, data = train, kernel = "radial", cost = c_val)
  svm_models[[i]] <- cand_svm

  tr_raw  <- predict(cand_svm, newdata = train)
  va_raw  <- predict(cand_svm, newdata = val)
  tr_pred <- ifelse(tr_raw < 0, 0, tr_raw)
  va_pred <- ifelse(va_raw < 0, 0, va_raw)

  tr_m <- evaluate(train$cnt, tr_pred)
  va_m <- evaluate(val$cnt, va_pred)

  svm_tuning$Train_RMSE[i] <- round(tr_m["RMSE"], 3)
  svm_tuning$Val_MAE[i]    <- round(va_m["MAE"], 3)
  svm_tuning$Val_MSE[i]    <- round(va_m["MSE"], 3)
  svm_tuning$Val_RMSE[i]   <- round(va_m["RMSE"], 3)
  svm_tuning$Val_R2[i]     <- round(va_m["R2"], 4)
}

# Select best SVM cost on Validation RMSE
best_svm_idx  <- which.min(svm_tuning$Val_RMSE)
best_svm_cost <- svm_tuning$cost[best_svm_idx]
svm_model     <- svm_models[[best_svm_idx]]

svm_train_raw  <- predict(svm_model, newdata = train)
svm_val_raw    <- predict(svm_model, newdata = val)
svm_val_neg    <- sum(svm_val_raw < 0)
svm_train_pred <- ifelse(svm_train_raw < 0, 0, svm_train_raw)
svm_val_pred   <- ifelse(svm_val_raw < 0, 0, svm_val_raw)

svm_train_metrics <- evaluate(train$cnt, svm_train_pred)
svm_val_metrics   <- evaluate(val$cnt, svm_val_pred)

# Updated Validation comparison across all 4 models (winner frozen before Test)
val_comparison <- rbind(
  Baseline_Hourly_Mean = round(base_val_metrics, 3),
  Multiple_Linear_Reg  = round(lm_val_metrics, 3),
  SVM_Radial_Lab7      = round(svm_val_metrics, 3),
  CART_Regression_Tree = round(tree_val_metrics, 3)
)

cat("\n================ STEP 4B: MODEL 4 - RADIAL SVM (LAB 7) =================\n")
cat("SVM cost tuning results on Validation set:\n")
print(svm_tuning, row.names = FALSE)
cat("\nSelected best SVM: kernel = radial | cost =", best_svm_cost,
    "| negative raw val preds clipped to 0:", svm_val_neg, "\n\n")
cat("Updated Validation Set Comparison (All 4 Models - Winner Selected Here):\n")
print(val_comparison)
cat("========================================================================\n")

# Save SVM tuning table for the report
write.csv(svm_tuning, "results/4_svm_tuning.csv", row.names = FALSE)


# ==============================================================
# STEP 5: Final Evaluation on Held-Out Test Set + F13-F15 + S06-S07
# ==============================================================

# 5a. Predict ONCE on the untouched Held-Out Test Set (n = 2,607)
base_test_pred <- predict_hourly_baseline(test, hourly_means)

lm_test_raw    <- predict(lm_model, newdata = test)
lm_test_neg    <- sum(lm_test_raw < 0)
lm_test_pred   <- ifelse(lm_test_raw < 0, 0, lm_test_raw)

svm_test_raw   <- predict(svm_model, newdata = test)
svm_test_neg   <- sum(svm_test_raw < 0)
svm_test_pred  <- ifelse(svm_test_raw < 0, 0, svm_test_raw)

tree_test_pred <- predict(tree_model, newdata = test)

# 5b. Compute all 4 required metrics (MAE, MSE, RMSE, R2) on Train, Val, and Test
base_test_metrics <- evaluate(test$cnt, base_test_pred)
lm_test_metrics   <- evaluate(test$cnt, lm_test_pred)
svm_test_metrics  <- evaluate(test$cnt, svm_test_pred)
tree_test_metrics <- evaluate(test$cnt, tree_test_pred)

# Helper for % RMSE improvement vs Hourly Mean Baseline
rmse_gain <- function(base_rmse, model_rmse) {
  round(100 * (base_rmse - model_rmse) / base_rmse, 2)
}

# Build comprehensive results table across Training, Validation, and Testing
model_names <- c("Baseline (Hourly Mean)",
                 "Multiple Linear Regression (lm)",
                 paste0("Radial SVM (e1071, cost=", best_svm_cost, ")"),
                 paste0("CART Regression Tree (cp=", best_cp, ", depth=", best_maxdepth, ")"))

all_results <- data.frame(
  Model = rep(model_names, 3),
  Partition = c(rep("Training", 4), rep("Validation", 4), rep("Testing", 4)),
  MAE = round(c(
    base_train_metrics["MAE"], lm_train_metrics["MAE"], svm_train_metrics["MAE"], tree_train_metrics["MAE"],
    base_val_metrics["MAE"],   lm_val_metrics["MAE"],   svm_val_metrics["MAE"],   tree_val_metrics["MAE"],
    base_test_metrics["MAE"],  lm_test_metrics["MAE"],  svm_test_metrics["MAE"],  tree_test_metrics["MAE"]
  ), 3),
  MSE = round(c(
    base_train_metrics["MSE"], lm_train_metrics["MSE"], svm_train_metrics["MSE"], tree_train_metrics["MSE"],
    base_val_metrics["MSE"],   lm_val_metrics["MSE"],   svm_val_metrics["MSE"],   tree_val_metrics["MSE"],
    base_test_metrics["MSE"],  lm_test_metrics["MSE"],  svm_test_metrics["MSE"],  tree_test_metrics["MSE"]
  ), 2),
  RMSE = round(c(
    base_train_metrics["RMSE"], lm_train_metrics["RMSE"], svm_train_metrics["RMSE"], tree_train_metrics["RMSE"],
    base_val_metrics["RMSE"],   lm_val_metrics["RMSE"],   svm_val_metrics["RMSE"],   tree_val_metrics["RMSE"],
    base_test_metrics["RMSE"],  lm_test_metrics["RMSE"],  svm_test_metrics["RMSE"],  tree_test_metrics["RMSE"]
  ), 3),
  R2 = round(c(
    base_train_metrics["R2"], lm_train_metrics["R2"], svm_train_metrics["R2"], tree_train_metrics["R2"],
    base_val_metrics["R2"],   lm_val_metrics["R2"],   svm_val_metrics["R2"],   tree_val_metrics["R2"],
    base_test_metrics["R2"],  lm_test_metrics["R2"],  svm_test_metrics["R2"],  tree_test_metrics["R2"]
  ), 4),
  RMSE_Gain_vs_Base_Pct = c(
    0, rmse_gain(base_train_metrics["RMSE"], lm_train_metrics["RMSE"]),
       rmse_gain(base_train_metrics["RMSE"], svm_train_metrics["RMSE"]),
       rmse_gain(base_train_metrics["RMSE"], tree_train_metrics["RMSE"]),
    0, rmse_gain(base_val_metrics["RMSE"],   lm_val_metrics["RMSE"]),
       rmse_gain(base_val_metrics["RMSE"],   svm_val_metrics["RMSE"]),
       rmse_gain(base_val_metrics["RMSE"],   tree_val_metrics["RMSE"]),
    0, rmse_gain(base_test_metrics["RMSE"],  lm_test_metrics["RMSE"]),
       rmse_gain(base_test_metrics["RMSE"],  svm_test_metrics["RMSE"]),
       rmse_gain(base_test_metrics["RMSE"],  tree_test_metrics["RMSE"])
  ),
  row.names = NULL
)

test_results <- all_results[all_results$Partition == "Testing", ]

# 5c. Save Test Predictions & Subgroup Error Analysis (pure base R)
test_preds_df <- data.frame(
  instant       = test$instant,
  dteday        = test$dteday,
  hr            = test$hr,
  day_type      = test$day_type,
  time_period   = test$time_period,
  weather_label = test$weather_label,
  actual        = test$cnt,
  pred_baseline = round(base_test_pred, 2),
  pred_lm       = round(lm_test_pred, 2),
  pred_svm      = round(svm_test_pred, 2),
  pred_tree     = round(tree_test_pred, 2),
  resid_tree    = round(test$cnt - tree_test_pred, 2)
)

# Subgroup error breakdown for the winning model (CART) vs LM & SVM
subgroup_rows <- list()
add_subgroup <- function(sub_df, category, label) {
  m_base <- evaluate(sub_df$actual, sub_df$pred_baseline)
  m_lm   <- evaluate(sub_df$actual, sub_df$pred_lm)
  m_svm  <- evaluate(sub_df$actual, sub_df$pred_svm)
  m_tree <- evaluate(sub_df$actual, sub_df$pred_tree)
  data.frame(
    Category      = category,
    Subgroup      = label,
    Hours         = nrow(sub_df),
    Mean_Actual   = round(mean(sub_df$actual), 2),
    Baseline_RMSE = round(m_base["RMSE"], 2),
    LM_RMSE       = round(m_lm["RMSE"], 2),
    SVM_RMSE      = round(m_svm["RMSE"], 2),
    CART_RMSE     = round(m_tree["RMSE"], 2),
    CART_MAE      = round(m_tree["MAE"], 2),
    CART_Bias     = round(mean(sub_df$resid_tree), 2)
  )
}

for (dt in c("Working Day", "Non-Working Day")) {
  subgroup_rows[[length(subgroup_rows) + 1]] <- add_subgroup(
    test_preds_df[test_preds_df$day_type == dt, ], "Day Type", dt
  )
}
for (tp in c("Night", "Morning", "Afternoon", "Evening")) {
  subgroup_rows[[length(subgroup_rows) + 1]] <- add_subgroup(
    test_preds_df[test_preds_df$time_period == tp, ], "Time Period", tp
  )
}
# High demand regime defined strictly on Training 90th percentile (zero test leakage)
train_p90 <- as.numeric(quantile(train$cnt, 0.90))
subgroup_rows[[length(subgroup_rows) + 1]] <- add_subgroup(
  test_preds_df[test_preds_df$actual >= train_p90, ],
  "Demand Level", paste0("High Demand (>= ", round(train_p90), "/hr)")
)
subgroup_rows[[length(subgroup_rows) + 1]] <- add_subgroup(
  test_preds_df[test_preds_df$actual < train_p90, ],
  "Demand Level", paste0("Normal Demand (< ", round(train_p90), "/hr)")
)
subgroup_errors <- do.call(rbind, subgroup_rows)

cat("\n================ STEP 5: FINAL HELD-OUT TEST EVALUATION (S07) ==========\n")
cat("Negative raw test predictions clipped to 0 -> LM:", lm_test_neg,
    "| SVM:", svm_test_neg, "| CART: 0\n\n")
print(test_results[, c("Model", "MAE", "MSE", "RMSE", "R2", "RMSE_Gain_vs_Base_Pct")],
      row.names = FALSE)
cat("\nGeneralization Check (Train vs Validation vs Test RMSE & R2):\n")
gen_check <- data.frame(
  Model      = model_names,
  Train_RMSE = all_results$RMSE[all_results$Partition == "Training"],
  Val_RMSE   = all_results$RMSE[all_results$Partition == "Validation"],
  Test_RMSE  = all_results$RMSE[all_results$Partition == "Testing"],
  Train_R2   = all_results$R2[all_results$Partition == "Training"],
  Val_R2     = all_results$R2[all_results$Partition == "Validation"],
  Test_R2    = all_results$R2[all_results$Partition == "Testing"]
)
print(gen_check, row.names = FALSE)
cat("\nHeld-Out Test Subgroup Error Analysis (Winning Model = CART):\n")
print(subgroup_errors, row.names = FALSE)
cat("========================================================================\n")

# Save final CSV results
write.csv(all_results,     "results/4_model_results.csv",   row.names = FALSE)
write.csv(test_preds_df,   "results/4_test_predictions.csv", row.names = FALSE)
write.csv(subgroup_errors, "results/4_subgroup_errors.csv", row.names = FALSE)


# ==============================================================
# STEP 6: Visualizations (F13, F14, F15) & Execution Evidence (S06, S07)
# ==============================================================
dir.create("charts", showWarnings = FALSE)
dir.create("results/screenshots", showWarnings = FALSE, recursive = TRUE)

# F13: Actual vs Predicted Hourly Rentals (Winning Model: Tuned CART on Test Set)
axis_max <- max(c(test_preds_df$actual, test_preds_df$pred_tree)) * 1.05
f13_label <- sprintf(
  "Selected Model: CART Regression Tree\n(cp = %.4f, maxdepth = %d, %d leaves)\nHeld-Out Test (n = %d hours)\nMAE  = %.2f bikes/hr\nRMSE = %.2f bikes/hr\nR2   = %.3f",
  best_cp, best_maxdepth, sum(tree_model$frame$var == "<leaf>"),
  nrow(test), tree_test_metrics["MAE"], tree_test_metrics["RMSE"], tree_test_metrics["R2"]
)

p_f13 <- ggplot(test_preds_df, aes(x = actual, y = pred_tree)) +
  geom_point(alpha = 0.25, size = 1.4, color = "#2563EB") +
  geom_abline(intercept = 0, slope = 1, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#0F172A", linewidth = 0.9) +
  annotate("label", x = 25, y = axis_max * 0.97, hjust = 0, vjust = 1,
           size = 3.3, fill = "#F8FAFC", label = f13_label) +
  coord_equal(xlim = c(0, axis_max), ylim = c(0, axis_max)) +
  labs(
    title    = "F13. Actual vs. Predicted Hourly Bike Rentals (Held-Out Test Set)",
    subtitle = "Tuned CART Tree | Red dashed = 1:1 perfect prediction; dark = linear fit",
    x        = "Actual Hourly Rentals (cnt)",
    y        = "Predicted Hourly Rentals (cnt)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.title.position = "plot")

ggsave("charts/F13_actual_vs_predicted.png", p_f13, width = 7.8, height = 6.2, dpi = 300)

# F14: Residual Distribution (Actual - Predicted) on Held-Out Test Set
res_mean <- mean(test_preds_df$resid_tree)
res_med  <- median(test_preds_df$resid_tree)
res_sd   <- sd(test_preds_df$resid_tree)
res_q05  <- as.numeric(quantile(test_preds_df$resid_tree, 0.05))
res_q95  <- as.numeric(quantile(test_preds_df$resid_tree, 0.95))

f14_label <- sprintf(
  "Residual = Actual - Predicted\nMean Bias = %+.2f bikes/hr\nMedian    = %+.2f bikes/hr\nStd Dev   = %.2f bikes/hr\n5th-95th  = [%.1f, %.1f]",
  res_mean, res_med, res_sd, res_q05, res_q95
)

p_f14 <- ggplot(test_preds_df, aes(x = resid_tree)) +
  geom_histogram(binwidth = 20, fill = "#0D9488", color = "white", alpha = 0.88) +
  geom_vline(xintercept = 0, color = "#0F172A", linewidth = 1) +
  geom_vline(xintercept = res_mean, color = "#DC2626", linetype = "dashed", linewidth = 0.9) +
  annotate("label", x = max(test_preds_df$resid_tree) * 0.98, y = Inf,
           hjust = 1, vjust = 1.15, size = 3.3, fill = "#F8FAFC", label = f14_label) +
  labs(
    title    = "F14. Held-Out Test Residual Distribution (Tuned CART Regression Tree)",
    subtitle = sprintf("Solid line = 0 error | Red dashed line = mean bias (%+.2f bikes/hr)", res_mean),
    x        = "Prediction Residual (Actual - Predicted, bikes/hour)",
    y        = "Number of Test Hours"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("charts/F14_residual_distribution.png", p_f14, width = 8.4, height = 5.2, dpi = 300)

# F15: Held-Out Test Error Comparison Across All 4 Models (MAE & RMSE)
short_labels <- c("Baseline\n(Hourly Mean)",
                  "Multiple Linear\nRegression (lm)",
                  paste0("Radial SVM\n(e1071, C=", best_svm_cost, ")"),
                  "Tuned CART\nRegression Tree")

f15_df <- data.frame(
  Model  = factor(rep(short_labels, 2), levels = short_labels),
  Metric = factor(rep(c("RMSE", "MAE"), each = 4), levels = c("RMSE", "MAE")),
  Error  = c(test_results$RMSE, test_results$MAE)
)

p_f15 <- ggplot(f15_df, aes(x = Model, y = Error, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.65), width = 0.58) +
  geom_text(aes(label = sprintf("%.1f", Error)),
            position = position_dodge(width = 0.65),
            vjust = -0.5, fontface = "bold", size = 3.5) +
  scale_fill_manual(values = c("RMSE" = "#1E3A8A", "MAE" = "#0D9488")) +
  scale_y_continuous(limits = c(0, max(f15_df$Error) * 1.16)) +
  labs(
    title    = "F15. Held-Out Test Set Error Comparison Across All Four Models",
    subtitle = sprintf("Lower is better | Test R2: Baseline=%.3f | LM=%.3f | SVM=%.3f | CART=%.3f",
                       base_test_metrics["R2"], lm_test_metrics["R2"],
                       svm_test_metrics["R2"], tree_test_metrics["R2"]),
    x        = "Model",
    y        = "Prediction Error (bikes/hour)",
    fill     = "Metric"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("charts/F15_model_comparison.png", p_f15, width = 8.6, height = 5.4, dpi = 300)

# Helper to render clean console-output screenshots (S06 & S07) using base R png()
save_console_image <- function(lines, filepath, title_text, width = 1150, height = 680) {
  png(filepath, width = width, height = height, res = 120)
  par(mar = c(0.6, 0.8, 1.8, 0.6), bg = "#0F172A")
  plot.new()
  title(main = title_text, col.main = "#38BDF8", cex.main = 1.1, font.main = 2, adj = 0)
  n_lines <- length(lines)
  y_pos <- seq(0.96, 0.04, length.out = max(n_lines, 1))
  text(x = 0.01, y = y_pos, labels = lines, adj = c(0, 0.5),
       family = "mono", cex = 0.78, col = "#F1F5F9")
  dev.off()
}

# Use wide console width so tables never wrap awkwardly in S06/S07
old_width <- getOption("width")
options(width = 140)

# Build S06 text (Split, Leakage Verification & Hyperparameter Tuning)
s06_lines <- c(
  "================ S06: DATA SPLIT, LEAKAGE CHECKS & TUNING ================",
  capture.output(print(split_summary, row.names = FALSE)),
  "--------------------------------------------------------------------------",
  paste("Overlap (Train/Val, Train/Test, Val/Test) :", overlap_tv, "/", overlap_tt, "/", overlap_vt, "(PASS)"),
  paste("Row conservation                          :", nrow(train), "+", nrow(val), "+", nrow(test), "=", nrow(data), "(PASS)"),
  paste("Factor level coverage in Training         :", levels_ok, "(PASS)"),
  paste("Leakage check (casual/registered excluded):", !any(forbidden %in% predictors), "(PASS)"),
  paste("Training-only cor(temp, atemp)            :", cor_temp_atemp_train, "(atemp excluded)"),
  paste("Predictors (9):", paste(predictors, collapse = ", ")),
  "",
  "--- Top 6 CART Hyperparameter Tuning Candidates (Validation Set) ---",
  capture.output(print(head(tuning_results, 6), row.names = FALSE)),
  "",
  "--- Radial SVM Cost Tuning (Validation Set, Lab 7 e1071) ---",
  capture.output(print(svm_tuning, row.names = FALSE))
)

# Build S07 text (Final Held-Out Test Evaluation, Generalization & Subgroups)
s07_lines <- c(
  "================ S07: FINAL HELD-OUT TEST SET EVALUATION =================",
  paste("Negative raw test preds clipped to 0 -> LM:", lm_test_neg, "| SVM:", svm_test_neg, "| CART: 0"),
  "",
  "--- Final Test Set Performance (n = 2,607 unseen hours) ---",
  capture.output(print(test_results[, c("Model", "MAE", "MSE", "RMSE", "R2", "RMSE_Gain_vs_Base_Pct")],
                       row.names = FALSE)),
  "",
  "--- Generalization Check (Train vs Validation vs Test) ---",
  capture.output(print(gen_check, row.names = FALSE)),
  "",
  "--- Subgroup Error Analysis on Held-Out Test Set (Winning Model: CART) ---",
  capture.output(print(subgroup_errors, row.names = FALSE))
)

# Save full text report + PNG execution evidence S06 and S07
writeLines(c(s06_lines, "", s07_lines), "results/4_model_output.txt")
save_console_image(s06_lines, "results/screenshots/S06_split_and_tuning.png",
                   "S06 - R Execution Evidence: ML Split, Leakage Checks & Validation Tuning",
                   width = 1180, height = 740)
save_console_image(s07_lines, "results/screenshots/S07_final_test_evaluation.png",
                   "S07 - R Execution Evidence: Final Held-Out Test Evaluation & Subgroup Errors",
                   width = 1420, height = 700)
options(width = old_width)

cat("\nSaved charts: charts/F13_actual_vs_predicted.png, F14_residual_distribution.png, F15_model_comparison.png\n")
cat("Saved evidence: results/4_model_output.txt, results/screenshots/S06_split_and_tuning.png, S07_final_test_evaluation.png\n")



