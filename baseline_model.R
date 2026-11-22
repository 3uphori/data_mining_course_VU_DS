# Original columns only, split from main.R.
train <- split.original$train
test  <- split.original$test

# --- 2) Logistic regression --------------------------------------------------
fit <- glm(Revenue ~ ., data = train, family = binomial())
test_prob <- predict(fit, newdata = test, type = "response")

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, fit_lr)

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
baseline_run <- evaluate(test$Revenue == "TRUE", test_prob, "Original",
  threshold = th)
print(baseline_run$metrics)
print(baseline_run$cm)
print(plot_prob_dist(list(Original = baseline_run),
                     "Predicted probability distribution (Original, test)",
                     threshold = th))
