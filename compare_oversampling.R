# Does oversampling help with the class imbalance, and which method helps most?
#
# Every model is trained on the engineered train set (split.eng) in four ways:
#   Original   train set as is (the reference)
#   Weighted   purchases weighted by n_no_purchase / n_purchase
#   SMOTE      oversampled train set (oversampling.R)
#   SMOTEENN   SMOTE, then noisy rows removed (oversampling.R)

# All are scored on the same, untouched test set by ROC AUC.
# Significance tested using paired DeLong test.
source("oversampling.R")

cmp.train <- split.eng$train
cmp.test  <- split.eng$test
alpha <- 0.05  # significance level of the DeLong tests

# Synthetic oversampling
set.seed(par.yyyy)
train.smote <- oversample(cmp.train, method = "smote")
set.seed(par.yyyy)
train.smoteenn <- oversample(cmp.train, method = "smoteenn")

fit_logistic <- function(train, balanced = FALSE) {
  ratio <- sum(train$Revenue == "FALSE") / sum(train$Revenue == "TRUE")
  case_weights <- if (balanced) ifelse(train$Revenue == "TRUE", ratio, 1)
  fit <- glm(Revenue ~ ., data = train, family = quasibinomial(),
             weights = case_weights)
  predict(fit, newdata = cmp.test, type = "response")
}


models <- list(
  Logistic = fit_logistic,
  Tree = function(train, balanced = FALSE) {
    set.seed(par.yyyy)  # fixes the cross-validation folds of the pruning
    fit_tree(train, cmp.test, balanced = balanced)$prob
  },
  RF = function(train, balanced = FALSE) {
    fit_rf(train, cmp.test, num_trees = par.trees, balanced = balanced)$prob
  },
  XGB = function(train, balanced = FALSE) {
    fit_xgb(train, cmp.test, balanced = balanced)$prob
  },
  SVM = function(train, balanced = FALSE) {
    fit_svm(train, cmp.test, cost = best_cost_eng, balanced = balanced)$prob
  }
)

y <- cmp.test$Revenue == "TRUE"
comparison <- list()
for (model in names(models)) {
  fit <- models[[model]]
  cmp_runs <- list(
    Original = evaluate(y, fit(cmp.train), "Original"),
    Weighted = evaluate(y, fit(cmp.train, balanced = TRUE), "Weighted"),
    SMOTE    = evaluate(y, fit(train.smote), "SMOTE"),
    SMOTEENN = evaluate(y, fit(train.smoteenn), "SMOTEENN")
  )
  save_plot(plot_roc(cmp_runs, paste(model, "- ROC curves by imbalance method (engineered features, test)")))

  for (method in c("Weighted", "SMOTE", "SMOTEENN")) {
    comparison[[length(comparison) + 1]] <- data.table(
      model = model,
      method = method,
      auc_original = cmp_runs$Original$metrics$roc_auc,
      auc_method = cmp_runs[[method]]$metrics$roc_auc,
      p_value = delong_test(cmp_runs$Original, cmp_runs[[method]])
    )
  }
}
comparison <- rbindlist(comparison)

# Effect of each method on each model, compared with Original.
comparison[, change := auc_method - auc_original]
comparison[, result := fifelse(p_value >= alpha, "no significant change",
                               fifelse(change > 0, "improved", "harmed"))]
print(comparison[, .(model, method,
                     auc_original = round(auc_original, 4),
                     auc_method = round(auc_method, 4),
                     change = round(change, 4),
                     p_value = signif(p_value, 3),
                     result)])

# Winner: most significant improvements with no significant harm. Ties resolved by mean AUC change
summary_by_method <- comparison[, .(improved = sum(result == "improved"),
                                    harmed = sum(result == "harmed"),
                                    mean_change = round(mean(change), 4)),
                                by = method]
print(summary_by_method)
candidates <- summary_by_method[improved > 0 & harmed == 0][order(-improved, -mean_change)]
winner <- if (nrow(candidates) > 0) candidates$method[1] else "none"
cat("\nWinning method:", winner, "\n")
