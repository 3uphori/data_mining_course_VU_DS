# Original features, split from main.R.
train <- split.original$train
test  <- split.original$test

# --- 1) Cost C chosen by out-of-fold AUC -------------------------------------
cv_auc <- function(cost, nfold = 5) {
  set.seed(par.yyyy)
  folds <- caret::createFolds(train$Revenue, k = nfold)
  oof <- numeric(nrow(train))
  for (idx in folds) oof[idx] <- fit_svm(train[-idx], train[idx], cost)$prob
  as.numeric(pROC::auc(pROC::roc(train$Revenue == "TRUE", oof,
                                 levels = c(FALSE, TRUE), direction = "<",
                                 quiet = TRUE)))
}

costs <- 10^seq(-3, 1, length.out = 5)
cv_res <- data.frame(cost = costs, cv_auc = sapply(costs, cv_auc))
print(cv_res)
best_cost <- cv_res$cost[which.max(cv_res$cv_auc)]

fit_best <- function(tr, te) fit_svm(tr, te, cost = best_cost)
svm <- fit_best(train, test)
print(sort(svm$fit$W[1, ], decreasing = TRUE))   # coefficients (last = Bias)

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, fit_best)

# --- 2) Evaluation (test set, threshold tuned for F1 on train) ---------------
svm_run <- evaluate(test$Revenue == "TRUE", svm$prob, "SVM Original",
  threshold = th)
print(svm_run$metrics)
print(svm_run$cm)
print(plot_prob_dist(list("SVM Original" = svm_run),
                     "Predicted probability distribution (SVM Original, test)",
                     threshold = th))
