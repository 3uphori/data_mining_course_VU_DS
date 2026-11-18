# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 2) Random forest --------------------------------------------------------
rf <- fit_rf(train, test, num_trees = par.trees)
print(round(sort(rf$fit$variable.importance, decreasing = TRUE), 1))

# --- 3) Evaluation (test set, threshold = 0.5) -------------------------------
rf_eng_run <- evaluate(test$Revenue == "TRUE", rf$prob, "RF Engineered")
print(rf_eng_run$metrics)
print(rf_eng_run$cm)
print(plot_prob_dist(list("RF Engineered" = rf_eng_run),
                     "Predicted probability distribution (RF Engineered, test)"))
