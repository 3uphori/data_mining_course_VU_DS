# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 1) Linear SVM (standard scaling) ----------------------------------------
# Same interface as fit_rf / fit_xgb / fit_lr. The scaling is fitted on the
# training rows only, inside the function, so it is refitted in every fold.
# Class weights are used only when no resampling is active (par.resample), so
# the imbalance is corrected by one method at a time.
fit_svm <- function(train, test, cost = 1,
                    balanced = !exists("par.resample") || is.null(par.resample)) {
  used <- resample_train(train)
  mm <- function(d) model.matrix(~ . - 1, data = as.data.frame(d[, !"Revenue"]))
  x_train <- mm(used)
  x_test  <- mm(test)[, colnames(x_train), drop = FALSE]

  mu <- colMeans(x_train); sdv <- apply(x_train, 2, sd); sdv[sdv == 0] <- 1
  sc <- function(x) sweep(sweep(x, 2, mu, "-"), 2, sdv, "/")

  w <- if (balanced) c("FALSE" = 1, "TRUE" = sum(used$Revenue == "FALSE") /
                                             sum(used$Revenue == "TRUE")) else NULL
  fit <- LiblineaR(sc(x_train), used$Revenue, type = 1, cost = cost,
                   bias = 1, wi = w)

  # Binary case: only the first column is informative, its sign refers to
  # the first class in fit$ClassNames.
  ds <- predict(fit, sc(x_test), decisionValues = TRUE)$decisionValues[, 1]
  s  <- if (fit$ClassNames[1] == "TRUE") ds else -ds
  list(fit = fit, prob = correct_prior(plogis(s), train, used))
}

# --- 2) Cost C chosen by out-of-fold AUC -------------------------------------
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

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
svm_eng_run <- evaluate(test$Revenue == "TRUE", svm$prob, "SVM Engineered",
  threshold = th)
print(svm_eng_run$metrics)
print(svm_eng_run$cm)
print(plot_prob_dist(list("SVM Engineered" = svm_eng_run),
                     "Predicted probability distribution (SVM Engineered, test)",
                     threshold = th))