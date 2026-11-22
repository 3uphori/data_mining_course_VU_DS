set.seed(par.yyyy)  # fixes the rpart cross-validation folds

# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 2) Decision tree --------------------------------------------------------
tree <- fit_tree(train, test)
print(round(tree$fit$variable.importance, 1))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, fit_tree)

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
tree_eng_run <- evaluate(test$Revenue == "TRUE", tree$prob, "Tree Engineered",
  threshold = th)
print(tree_eng_run$metrics)
print(tree_eng_run$cm)
print(plot_prob_dist(list("Tree Engineered" = tree_eng_run),
                     "Predicted probability distribution (Tree Engineered, test)",
                     threshold = th))
