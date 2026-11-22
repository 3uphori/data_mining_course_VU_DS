# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 2) Logistic regression --------------------------------------------------
fit <- glm(Revenue ~ ., data = train, family = binomial())
test_prob <- predict(fit, newdata = test, type = "response")

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, fit_lr)

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
eng_run <- evaluate(test$Revenue == "TRUE", test_prob, "Engineered",
  threshold = th)
print(eng_run$metrics)
print(eng_run$cm)
print(plot_prob_dist(list(Engineered = eng_run),
                     "Predicted probability distribution (Engineered, test)",
                     threshold = th))
