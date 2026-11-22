# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 2) Random forest --------------------------------------------------------
rf <- fit_rf(train, test, num_trees = par.trees)
print(round(sort(rf$fit$variable.importance, decreasing = TRUE), 1))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, function(tr, te) fit_rf(tr, te, num_trees = par.trees))

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
rf_eng_run <- evaluate(test$Revenue == "TRUE", rf$prob, "RF Engineered",
  threshold = th)
print(rf_eng_run$metrics)
print(rf_eng_run$cm)
print(plot_prob_dist(list("RF Engineered" = rf_eng_run),
                     "Predicted probability distribution (RF Engineered, test)",
                     threshold = th))
