library(data.table)
library(caret)
set.seed(par.yyyy)

# Original columns only. Engineered features are left out of this baseline.
base_cols <- c(
  "Administrative", "Administrative_Duration", "Informational",
  "Informational_Duration", "ProductRelated", "ProductRelated_Duration",
  "BounceRates", "ExitRates", "PageValues", "SpecialDay", "Month",
  "OperatingSystems", "Browser", "Region", "TrafficType", "VisitorType",
  "Weekend", "Revenue"
)

model_dt <- as.data.table(dt)[, ..base_cols]
model_dt[, Revenue := factor(Revenue, levels = c(FALSE, TRUE))]

# --- 1) Stratified split on Revenue ------------------------------------------
idx <- createDataPartition(model_dt$Revenue, p = 0.8, list = FALSE)
train <- model_dt[idx]
test  <- model_dt[-idx]
cat("Train purchase rate:", mean(train$Revenue == TRUE), "\n")
cat("Test  purchase rate:", mean(test$Revenue == TRUE), "\n")

fct_cols <- setdiff(names(train)[sapply(train, is.factor)], "Revenue")
bin_rare_split(train, test, fct_cols, par.rare)

# --- 2) Logistic regression --------------------------------------------------
fit <- glm(Revenue ~ ., data = train, family = binomial())
test_prob <- predict(fit, newdata = test, type = "response")

# --- 3) Evaluation (test set, threshold = 0.5) -------------------------------
baseline_run <- evaluate(test$Revenue == "TRUE", test_prob, "Original")
print(baseline_run$metrics)
print(baseline_run$cm)
