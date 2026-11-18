set.seed(par.yyyy)  # fixes the rpart cross-validation folds

# Engineered features, split from main.R.
train <- split.eng$train
test  <- split.eng$test

# --- 2) Decision tree --------------------------------------------------------
tree <- fit_tree(train, test)
print(round(tree$fit$variable.importance, 1))

# --- 3) Evaluation (test set, threshold = 0.5) -------------------------------
tree_eng_run <- evaluate(test$Revenue == "TRUE", tree$prob, "Tree Engineered")
print(tree_eng_run$metrics)
print(tree_eng_run$cm)
print(plot_prob_dist(list("Tree Engineered" = tree_eng_run),
                     "Predicted probability distribution (Tree Engineered, test)"))
