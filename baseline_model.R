library(data.table)
library(caret)
library(pROC)
library(ggplot2)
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

# Levels rarer than par.rare in train are merged into Other. A level that
# falls only in test has train share 0, so it is merged as well. Test uses
# the same map, and every remaining level is one the model has seen.
fct_cols <- setdiff(names(train)[sapply(train, is.factor)], "Revenue")
for (col in fct_cols) {
  original <- levels(train[[col]])
  rare <- names(which(prop.table(table(train[[col]])) < par.rare))
  if (length(setdiff(rare, "Other")) == 0L) next
  cat(col, "merged into Other:", paste(rare, collapse = ", "), "\n")
  recode <- function(x) {
    x <- as.character(x)
    x[x %in% rare] <- "Other"
    x
  }
  train_x <- recode(train[[col]])
  test_x <- recode(test[[col]])
  kept <- original[!original %in% setdiff(rare, "Other")]
  if (any(train_x == "Other") && !"Other" %in% kept) kept <- c(kept, "Other")
  train[, (col) := factor(train_x, levels = kept)]
  test[, (col) := factor(test_x, levels = kept)]
}

# --- 2) Logistic regression --------------------------------------------------
fit <- glm(Revenue ~ ., data = train, family = binomial())
test_prob <- predict(fit, newdata = test, type = "response")

# --- 3) ROC & AUC (test set) -------------------------------------------------
roc_obj <- roc(
  response = test$Revenue,
  predictor = test_prob,
  levels = c(FALSE, TRUE),
  direction = "<"
)
auc_val <- as.numeric(auc(roc_obj))
cat("Test AUC:", round(auc_val, 4), "\n")

roc_df <- data.table(
  fpr = 1 - roc_obj$specificities,
  tpr = roc_obj$sensitivities
)
ggplot(roc_df, aes(x = fpr, y = tpr)) +
  geom_line(linewidth = 1, colour = par.col.cat[1]) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
  coord_equal() +
  labs(
    title = paste0("Baseline logistic regression, test AUC = ", round(auc_val, 3)),
    x = "False positive rate",
    y = "True positive rate"
  ) +
  theme_minimal()

# --- 4) Threshold 0.5 --------------------------------------------------------
test_class <- factor(test_prob >= 0.5, levels = c(FALSE, TRUE))
cm <- confusionMatrix(
  data = test_class,
  reference = test$Revenue,
  positive = "TRUE",
  mode = "prec_recall"
)
print(cm)

# --- 5) Confusion matrix plot ------------------------------------------------
cm_long <- as.data.table(cm$table)
setnames(cm_long, c("Prediction", "Reference", "n"))
ggplot(cm_long, aes(x = Reference, y = Prediction, fill = n)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = n), colour = "grey20", size = 5) +
  scale_fill_gradient(low = par.col.grad["mid"], high = par.col.cat[1]) +
  labs(
    title = "Confusion matrix (test, threshold = 0.5)",
    x = "Actual",
    y = "Predicted"
  ) +
  theme_minimal()
