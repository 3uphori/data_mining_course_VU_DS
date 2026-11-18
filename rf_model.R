# Original columns only, split from main.R.
train <- split.original$train
test  <- split.original$test

# --- 2) Random forest --------------------------------------------------------
rf <- fit_rf(train, test, num_trees = par.trees)
print(round(sort(rf$fit$variable.importance, decreasing = TRUE), 1))

# --- 3) Evaluation (test set, threshold = 0.5) -------------------------------
rf_run <- evaluate(test$Revenue == "TRUE", rf$prob, "RF Original")
print(rf_run$metrics)
print(rf_run$cm)
print(plot_prob_dist(list("RF Original" = rf_run),
                     "Predicted probability distribution (RF Original, test)"))
