library(data.table)
library(caret)
set.seed(par.yyyy)

# Engineered features. Season and IsHolidaySeason replace Month.
base_cols <- c(
  "Administrative_Log1p", "Administrative_Duration_Log1p", "Informational_Log1p",
  "Informational_Duration_Log1p", "ProductRelated_Log1p",
  "ProductRelated_Duration_Log1p", "BounceRates", "ExitRates",
  "PageValues_Log1p", "SpecialDay", "Season", "IsHolidaySeason",
  "OperatingSystems", "Browser",
  "Region", "TrafficType", "VisitorType", "Weekend", "HasAdministrative",
  "HasInformational", "HasPageValues", "CategoriesVisited",
  "AvgDurationPerPage", "Revenue"
)

model_dt <- as.data.table(dt)[, ..base_cols]
model_dt[, Revenue := factor(Revenue, levels = c(FALSE, TRUE))]
# NA when no pages were visited; glm would drop those rows
model_dt[is.na(AvgDurationPerPage), AvgDurationPerPage := 0]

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
eng_run <- evaluate(test$Revenue == "TRUE", test_prob, "Engineered")
print(eng_run$metrics)
print(eng_run$cm)
