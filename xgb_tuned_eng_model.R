# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 2) XGBoost, hyperparameters chosen from a grid by CV PR-AUC -------------
xgb <- fit_xgb_tuned(train, test)
print(xgb$best)
print(head(xgboost::xgb.importance(model = xgb$fit), 10))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, function(tr, te) fit_xgb_tuned(
  tr, te, grid = xgb$best[, .(max_depth, eta, min_child_weight, subsample)]))

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
xgb_tuned_eng_run <- evaluate(test$Revenue == "TRUE", xgb$prob, "XGB Tuned Engineered",
  threshold = th)
print(xgb_tuned_eng_run$metrics)
print(xgb_tuned_eng_run$cm)
print(plot_prob_dist(list("XGB Tuned Engineered" = xgb_tuned_eng_run),
                     "Predicted probability distribution (XGB Tuned Engineered, test)",
                     threshold = th))
