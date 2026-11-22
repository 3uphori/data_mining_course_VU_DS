# Compares different oversampling / class-imbalance methods on:
# LogisticRegression, DecisionTree and RandomForrest algorithms for a quick view
source("oversampling.R")

test <- split.original$test

# Predictors: fit on train, return P(Revenue = TRUE) for newdata.
pred_logistic <- function(train, newdata, weighted = FALSE) {
  w <- if (weighted) ifelse(train$Revenue == "TRUE",
                            sum(train$Revenue == "FALSE") / sum(train$Revenue == "TRUE"), 1)
  # Fractional weights trigger a harmless "non-integer #successes" warning.
  fit <- withCallingHandlers(
    glm(Revenue ~ ., data = train, family = binomial(), weights = w),
    warning = function(w) if (grepl("non-integer", conditionMessage(w)))
      invokeRestart("muffleWarning"))
  predict(fit, newdata = newdata, type = "response")
}
pred_tree <- function(train, newdata, weighted = FALSE) {
  set.seed(par.yyyy)  # fixes the rpart cross-validation folds
  # balanced = TRUE is rpart's equal class priors, i.e. class weighting. Pruning
  # uses cross-validation on the training rows (optimistic on oversampled data).
  # allow_root = FALSE: the unweighted tree would otherwise collapse to the root.
  fit_tree(train, newdata, balanced = weighted, allow_root = FALSE)$prob
}
pred_forest <- function(train, newdata, weighted = FALSE) {
  cw <- if (weighted) c(1, sum(train$Revenue == "FALSE") / sum(train$Revenue == "TRUE"))
  fit_rf(train, newdata, num_trees = par.trees, class_weights = cw)$prob
}

# Resample the training set only; the test set stays untouched and identical.
train.smote    <- oversample(split.original$train, method = "smote", seed = par.yyyy)
train.smoteenn <- oversample(split.original$train, method = "smoteenn", seed = par.yyyy)

# Threshold maximising F1 on out-of-fold predictions of the training set.
tune_threshold <- function(predictor, train, folds = 5) {
  set.seed(par.yyyy)
  oof <- numeric(nrow(train))
  for (hold in caret::createFolds(train$Revenue, k = folds)) {
    oof[hold] <- predictor(train[-hold], train[hold])
  }
  y <- train$Revenue == "TRUE"
  grid <- seq(0.01, 0.99, by = 0.01)
  f1 <- sapply(grid, function(t) {
    tp <- sum(oof >= t & y)
    if (tp == 0) return(0)
    2 * tp / (sum(oof >= t) + sum(y))
  })
  grid[which.max(f1)]
}

# Fits one model under every strategy and reports the comparison.
compare_model <- function(predictor, name) {
  y <- test$Revenue == "TRUE"
  thr <- tune_threshold(predictor, split.original$train)
  p.orig <- predictor(split.original$train, test)
  runs <- list(
    evaluate(y, p.orig, paste(name, "Original")),
    evaluate(y, predictor(split.original$train, test, weighted = TRUE),
             paste(name, "Weighted")),
    evaluate(y, predictor(train.smote, test), paste(name, "SMOTE")),
    evaluate(y, predictor(train.smoteenn, test), paste(name, "SMOTEENN"))
  )
  names(runs) <- sapply(runs, `[[`, "label")
  # Same model and probabilities as Original, only the decision rule differs,
  # so ROC AUC is identical and it is left out of the ROC / DeLong / probability plots.
  tuned <- evaluate(y, p.orig, paste0(name, " Tuned (t=", thr, ")"), threshold = thr)

  all_runs <- c(runs, setNames(list(tuned), tuned$label))

  cat("\n==", name, "==\n")
  print(results_table(all_runs))
  for (i in 2:4) delong_test(runs[[1]], runs[[i]])
  save_plot(plot_roc(runs, paste(name, "imbalance handling: test ROC curves")))
  save_plot(plot_cm(all_runs,
                    paste(name, "imbalance handling: confusion matrices (test)")))
  save_plot(plot_prob_dist(runs, paste(name, "imbalance handling: predicted probability distributions (test, threshold = 0.5)")))
  all_runs
}

over_runs <- compare_model(pred_logistic, "Logistic")
tree_runs <- compare_model(pred_tree, "Tree")
rf_runs   <- compare_model(pred_forest, "RF")
