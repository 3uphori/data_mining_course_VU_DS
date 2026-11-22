# Original columns only, split from main.R.
train <- split.original$train
test  <- split.original$test

# --- 2) XGBoost, hyperparameters chosen from a grid by CV PR-AUC -------------
xgb <- fit_xgb_tuned(train, test)
print(xgb$best)
print(head(xgboost::xgb.importance(model = xgb$fit), 10))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, function(tr, te) fit_xgb_tuned(
  tr, te, grid = xgb$best[, .(max_depth, eta, min_child_weight, subsample)]))

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
xgb_tuned_run <- evaluate(test$Revenue == "TRUE", xgb$prob, "XGB Tuned Original",
  threshold = th)
print(xgb_tuned_run$metrics)
print(xgb_tuned_run$cm)
print(plot_prob_dist(list("XGB Tuned Original" = xgb_tuned_run),
                     "Predicted probability distribution (XGB Tuned Original, test)",
                     threshold = th))
