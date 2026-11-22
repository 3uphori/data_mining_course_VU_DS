# Original columns only, split from main.R.
train <- split.original$train
test  <- split.original$test

# --- 2) Random forest --------------------------------------------------------
rf <- fit_rf(train, test, num_trees = par.trees)
print(round(sort(rf$fit$variable.importance, decreasing = TRUE), 1))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, function(tr, te) fit_rf(tr, te, num_trees = par.trees))

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
rf_run <- evaluate(test$Revenue == "TRUE", rf$prob, "RF Original",
  threshold = th)
print(rf_run$metrics)
print(rf_run$cm)
print(plot_prob_dist(list("RF Original" = rf_run),
                     "Predicted probability distribution (RF Original, test)",
                     threshold = th))
