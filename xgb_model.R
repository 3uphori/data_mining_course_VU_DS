# Original columns only, split from main.R.
train <- split.original$train
test  <- split.original$test

# --- 2) XGBoost --------------------------------------------------------------
xgb <- fit_xgb(train, test)
print(head(xgboost::xgb.importance(model = xgb$fit), 10))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, fit_xgb)

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
xgb_run <- evaluate(test$Revenue == "TRUE", xgb$prob, "XGB Original",
  threshold = th)
print(xgb_run$metrics)
print(xgb_run$cm)
print(plot_prob_dist(list("XGB Original" = xgb_run),
                     "Predicted probability distribution (XGB Original, test)",
                     threshold = th))
