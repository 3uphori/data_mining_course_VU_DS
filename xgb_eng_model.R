# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 2) XGBoost --------------------------------------------------------------
xgb <- fit_xgb(train, test)
print(head(xgboost::xgb.importance(model = xgb$fit), 10))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, fit_xgb)

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
xgb_eng_run <- evaluate(test$Revenue == "TRUE", xgb$prob, "XGB Engineered",
  threshold = th)
print(xgb_eng_run$metrics)
print(xgb_eng_run$cm)
print(plot_prob_dist(list("XGB Engineered" = xgb_eng_run),
                     "Predicted probability distribution (XGB Engineered, test)",
                     threshold = th))
