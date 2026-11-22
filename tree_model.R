set.seed(par.yyyy)  # fixes the rpart cross-validation folds

# Original columns only, split from main.R.
train <- split.original$train
test  <- split.original$test

# --- 2) Decision tree --------------------------------------------------------
tree <- fit_tree(train, test)
print(round(tree$fit$variable.importance, 1))

# Cutoff with the best F1, chosen on train (out-of-fold)
th <- f1_threshold(train, fit_tree)

# --- 3) Evaluation (test set, threshold tuned for F1 on train) ---------------
tree_run <- evaluate(test$Revenue == "TRUE", tree$prob, "Tree Original",
  threshold = th)
print(tree_run$metrics)
print(tree_run$cm)
print(plot_prob_dist(list("Tree Original" = tree_run),
                     "Predicted probability distribution (Tree Original, test)",
                     threshold = th))
