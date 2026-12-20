# ==============================================================
# 4_model.R  -  Machine learning: predict cnt (bikes per hour)
# Input : results/bike_cleaned.csv
# Models: Linear Regression and Decision Tree (rpart)
# ==============================================================

library(rpart)
library(ggplot2)

data <- read.csv("results/bike_cleaned.csv")

# ---- Step 1: Choose the input columns -----------------------
# NOT used: casual + registered (they add up to cnt = leakage),
#           atemp (almost the same as temp), instant (just a row number)
# Categories stored as numbers become factors, so R treats them as groups.
data$hr         <- factor(data$hr)
data$season     <- factor(data$season)
data$mnth       <- factor(data$mnth)
data$weathersit <- factor(ifelse(data$weathersit == 4, 3, data$weathersit))  # only 3 rows have code 4

formula <- cnt ~ hr + workingday + season + yr + mnth + weathersit + temp + hum + windspeed


# ---- Step 2: Split into training and test sets (80% / 20%) --
set.seed(484)                                  # same split every time
train_rows <- sample(nrow(data), 0.8 * nrow(data))
train <- data[train_rows, ]
test  <- data[-train_rows, ]
nrow(train)
nrow(test)


# ---- Step 3: Train the models -------------------------------
lm_model   <- lm(formula, data = train)
tree_model <- rpart(formula, data = train, method = "anova", cp = 0.001)


# ---- Step 4: Predict on the test set ------------------------
lm_pred   <- predict(lm_model, test)
tree_pred <- predict(tree_model, test)
baseline  <- rep(mean(train$cnt), nrow(test))   # "always guess the average"


# ---- Step 5: Evaluate ---------------------------------------
# MAE  = average size of the error
# RMSE = like MAE but punishes big errors more
# R2   = share of the variation the model explains (1 = perfect)
evaluate <- function(actual, predicted) {
  c(MAE  = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    R2   = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2))
}

results <- rbind(Baseline          = evaluate(test$cnt, baseline),
                 Linear_Regression = evaluate(test$cnt, lm_pred),
                 Decision_Tree     = evaluate(test$cnt, tree_pred))
round(results, 3)


# ---- Step 6: Chart - actual vs predicted (best model) -------
dir.create("charts", showWarnings = FALSE)
p <- ggplot(data.frame(actual = test$cnt, predicted = tree_pred),
            aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.2) +
  geom_abline(color = "red") +                 # perfect predictions lie on this line
  labs(title = "Decision tree: actual vs predicted", x = "Actual bikes", y = "Predicted bikes")
print(p)
ggsave("charts/7_actual_vs_predicted.png", p, width = 7, height = 4.5)


# ---- Save the results (for the report) ----------------------
dir.create("results", showWarnings = FALSE)
write.csv(round(results, 3), "results/4_model_results.csv")
write.csv(data.frame(train_rows = nrow(train), test_rows = nrow(test)),
          "results/4_train_test_split.csv", row.names = FALSE)