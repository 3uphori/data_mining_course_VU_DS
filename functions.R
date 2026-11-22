# Stacks all sessions as Group = Overall above the Revenue = TRUE and
# Revenue = FALSE subsets, so each session appears twice.
stack_overall <- function(dt, cols) {
  sub <- dt[, c(cols, "Revenue"), with = FALSE]
  out <- rbind(sub, sub)
  out[, Group := factor(c(rep("Overall", nrow(sub)), as.character(sub$Revenue)),
                        levels = c("Overall", "TRUE", "FALSE"))]
  out[]
}

# Distributions of all sessions above Revenue = TRUE above Revenue = FALSE.
plot_by_revenue <- function(dt, cols, geom, title) {
  dt <- stack_overall(dt, cols)
  plots <- lapply(cols, function(col) {
    ggplot(dt, aes(x = .data[[col]], fill = Group)) +
      geom +
      facet_grid(
        rows = vars(Group), scales = "free_y",
        labeller = as_labeller(c(Overall = "Overall",
                                 "TRUE" = "Revenue: TRUE",
                                 "FALSE" = "Revenue: FALSE"))
      ) +
      scale_fill_manual(values = c(Overall = par.col.cat[3],
                                   "TRUE" = par.col.cat[1],
                                   "FALSE" = par.col.cat[2])) +
      theme_minimal() +
      theme(legend.position = "none") +
      labs(x = col, y = "Count")
  })
  wrap_plots(plots, nrow = 1) + plot_annotation(title = title)
}

# Purchase share by level or bin; geom needs position = "fill".
# The dashed line marks the overall purchase rate.
plot_share_by_revenue <- function(dt, cols, geom, title) {
  plots <- lapply(cols, function(col) {
    ggplot(dt, aes(x = .data[[col]], fill = Revenue)) +
      geom +
      geom_hline(yintercept = mean(dt$Revenue), linetype = "dashed",
                 colour = "grey20") +
      scale_fill_manual(values = c("TRUE" = par.col.cat[1],
                                   "FALSE" = par.col.cat[2])) +
      scale_y_continuous(labels = label_percent()) +
      theme_minimal() +
      labs(x = col, y = "Share of Sessions")
  })
  wrap_plots(plots, nrow = 1, guides = "collect") +
    plot_annotation(title = title)
}

# Normal Q-Q plots in the same layout as plot_by_revenue.
plot_qq_by_revenue <- function(dt, cols, title) {
  dt <- stack_overall(dt, cols)
  plots <- lapply(cols, function(col) {
    ggplot(dt, aes(sample = .data[[col]], colour = Group)) +
      stat_qq(size = 0.6, na.rm = TRUE) +
      stat_qq_line(colour = "grey30", linetype = "dashed", na.rm = TRUE) +
      facet_grid(
        rows = vars(Group), scales = "free_y",
        labeller = as_labeller(c(Overall = "Overall",
                                 "TRUE" = "Revenue: TRUE",
                                 "FALSE" = "Revenue: FALSE"))
      ) +
      scale_colour_manual(values = c(Overall = par.col.cat[3],
                                     "TRUE" = par.col.cat[1],
                                     "FALSE" = par.col.cat[2])) +
      theme_minimal() +
      theme(legend.position = "none", plot.title = element_text(size = 10)) +
      labs(title = col, x = "Theoretical Quantiles", y = "Sample Quantiles")
  })
  wrap_plots(plots, nrow = 1) + plot_annotation(title = title)
}

# Pooled scatter plots, densities and pairwise correlations.
plot_pairs <- function(dt, cols, title) {
  ggpairs(
    dt, columns = cols, title = title, progress = FALSE,
    columnLabels = gsub("_", " ", cols),
    labeller = label_wrap_gen(width = 12),
    lower = list(continuous = wrap("points", colour = par.col.cat[3],
                                   alpha = 0.15, size = 0.4, na.rm = TRUE)),
    diag = list(continuous = wrap("densityDiag", colour = par.col.cat[3],
                                  na.rm = TRUE)),
    upper = list(continuous = wrap("cor", size = 2.5, na.rm = TRUE))
  ) +
    theme_minimal() +
    theme(strip.text = element_text(size = 7),
          axis.text = element_text(size = 6),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))
}

# Merge factor levels holding less than threshold into Other.
bin_rare <- function(x, threshold) {
  rare <- names(which(prop.table(table(x)) < threshold))
  if (length(rare) == 0) return(x)
  levels(x)[levels(x) %in% rare] <- "Other"
  factor(x, levels = c(setdiff(levels(x), "Other"), "Other"))
}

# Numeric summaries ignore missing observations without changing dt.
# A column with no observed values receives NA for every statistic.
describe_num <- function(dt) {
  stats <- lapply(dt, function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0L) return(rep(NA_real_, 10L))
    c(mean(x), median(x), as.numeric(names(which.max(table(x)))),
      sd(x), min(x), max(x), max(x) - min(x),
      unname(quantile(x, 0.25)), unname(quantile(x, 0.75)), IQR(x))
  })
  result <- as.data.table(do.call(rbind, stats))
  setnames(result, c("mean", "median", "mode", "sd", "min", "max",
                     "range", "q1", "q3", "iqr"))
  result[, variable := factor(names(dt), levels = names(dt))]
  setcolorder(result, "variable")
  result[]
}

# Categorical summaries, one row per column.
describe_cat <- function(dt) {
  data.table(
    variable = factor(names(dt), levels = names(dt)),
    mode = sapply(dt, function(x) names(which.max(table(x)))),
    mode_pct = sapply(dt, function(x) round(100 * max(prop.table(table(x))), 1))
  )
}

# Modeling Helpers ---------------------------------

# Merge levels rare in train into Other, in train and test (by reference).
bin_rare_split <- function(train, test, cols, threshold) {
  for (col in cols) {
    original <- levels(train[[col]])
    rare <- names(which(prop.table(table(train[[col]])) < threshold))
    if (length(setdiff(rare, "Other")) == 0L) next
    cat(col, "merged into Other:", paste(rare, collapse = ", "), "\n")
    recode <- function(x) {
      x <- as.character(x)
      x[x %in% rare] <- "Other"
      x
    }
    train_x <- recode(train[[col]])
    test_x <- recode(test[[col]])
    kept <- original[!original %in% setdiff(rare, "Other")]
    if (any(train_x == "Other") && !"Other" %in% kept) kept <- c(kept, "Other")
    train[, (col) := factor(train_x, levels = kept)]
    test[, (col) := factor(test_x, levels = kept)]
  }
  invisible(NULL)
}

# Selects cols from dt, makes Revenue a factor, applies the train row indices
# idx and bins rare factor levels. Returns list(train, test). Reusing one idx
# gives every column setup the same train/test rows.
make_split <- function(dt, cols, idx) {
  model_dt <- as.data.table(dt)[, ..cols]
  model_dt[, Revenue := factor(Revenue, levels = c(FALSE, TRUE))]
  # NA when no pages were visited; glm would drop those rows
  if ("AvgDurationPerPage" %in% cols) {
    model_dt[is.na(AvgDurationPerPage), AvgDurationPerPage := 0]
  }
  train <- model_dt[idx]
  test  <- model_dt[-idx]
  cat("Train purchase rate:", mean(train$Revenue == TRUE), "\n")
  cat("Test  purchase rate:", mean(test$Revenue == TRUE), "\n")
  fct_cols <- setdiff(names(train)[sapply(train, is.factor)], "Revenue")
  bin_rare_split(train, test, fct_cols, par.rare)
  list(train = train, test = test)
}

<<<<<<< HEAD
# Classification tree grown deep, then pruned at the cp with the lowest
# cross-validated error. Returns the pruned tree and P(Revenue = TRUE) on test.
# allow_root = FALSE never prunes to the root: the unweighted tree is otherwise
# pruned to a single leaf (constant prediction, AUC 0.5) because with rare
# purchases no split lowers the cross-validated error.
fit_tree <- function(train, test, cp = 0.0005, balanced = TRUE,
                     minbucket = 10, maxdepth = 5, allow_root = TRUE) {
  # Equal class priors make the splits care about the rare purchase class.
  # Leaf probabilities are then inflated: rank them (AUC), don't read them as
  # real purchase rates.
  parms <- if (balanced) list(prior = c(0.5, 0.5)) else list(split = "gini")
  fit <- rpart::rpart(Revenue ~ ., data = train, method = "class",
                      parms = parms,
                      control = rpart::rpart.control(cp = cp, xval = 10,
                                                     minbucket = minbucket,
                                                     maxdepth = maxdepth))
  # Minimum cross-validated error. The 1-SE rule collapses to the root here,
  # since with rare purchases no tree clearly beats "always FALSE".
  cpt <- as.data.frame(fit$cptable)
  if (!allow_root && any(cpt$nsplit > 0)) cpt <- cpt[cpt$nsplit > 0, ]
  best_cp <- cpt$CP[which.min(cpt$xerror)]
  fit <- rpart::prune(fit, cp = best_cp)
  cat("Tree pruned at cp =", signif(best_cp, 3), "with",
      sum(fit$frame$var == "<leaf>"), "leaves\n")
=======
# Classification tree grown deep, then pruned at the cp with the lowest cross-validated error. 
fit_tree <- function(train, test, cp = 0.0005, balanced = FALSE,
                     minbucket = 10, maxdepth = 5) {
  # balanced = TRUE gives equal class priors, which make the splits care about
  # the rare purchase class but inflate the leaf probabilities (rank them, don't
  # read them as purchase rates). The default keeps natural probabilities.
  parms <- if (balanced) list(prior = c(0.5, 0.5)) else NULL
  # With natural priors the cross-validated error always picks the root (no tree
  # beats "always FALSE"), so the tree is not pruned and cp is 0; maxdepth and
  # minbucket limit its size instead.
  fit <- rpart::rpart(Revenue ~ ., data = train, method = "class",
                      parms = parms,
                      control = rpart::rpart.control(
                        cp = if (balanced) cp else 0,
                        xval = if (balanced) 10 else 0,
                        minbucket = minbucket, maxdepth = maxdepth))
  if (balanced) {
    # Minimum cross-validated error. The 1-SE rule collapses to the root here.
    cpt <- as.data.frame(fit$cptable)
    best_cp <- cpt$CP[which.min(cpt$xerror)]
    fit <- rpart::prune(fit, cp = best_cp)
  }
  cat("Tree has", sum(fit$frame$var == "<leaf>"), "leaves\n")
>>>>>>> 310e84abec76dbf9221714b5fc7d93eb48d9ae42
  list(fit = fit,
       prob = as.numeric(predict(fit, newdata = test, type = "prob")[, "TRUE"]))
}

# Random forest (ranger, multithreaded) with probability outputs at the natural
<<<<<<< HEAD
# class priors. Returns the fit and P(Revenue = TRUE) on test.
# class_weights (in factor level order, FALSE then TRUE) makes the splits
# cost-sensitive; NULL keeps the natural priors.
fit_rf <- function(train, test, num_trees = 100, threads = par.cores,
                   class_weights = NULL) {
  fit <- ranger::ranger(Revenue ~ ., data = train, num.trees = num_trees,
                        probability = TRUE, importance = "impurity",
                        num.threads = threads, seed = par.yyyy,
                        class.weights = class_weights)
=======
# class priors by default. Returns the fit and P(Revenue = TRUE) on test.
fit_rf <- function(train, test, num_trees = 100, threads = par.cores,
                   balanced = FALSE) {
  # balanced = TRUE: class weights n_neg/n_pos on purchases (priors of 0.5), which
  # only steer ranger's splits.
  # Probabilities are then inflated: rank them (AUC), don't read them as rates.
  w <- if (balanced) c(1, sum(train$Revenue == "FALSE") /
                         sum(train$Revenue == "TRUE")) else NULL
  fit <- ranger::ranger(Revenue ~ ., data = train, num.trees = num_trees,
                        probability = TRUE, importance = "impurity",
                        class.weights = w,
                        num.threads = threads, seed = par.yyyy)
>>>>>>> 310e84abec76dbf9221714b5fc7d93eb48d9ae42
  list(fit = fit,
       prob = as.numeric(predict(fit, data = test,
                                 num.threads = threads)$predictions[, "TRUE"]))
}

# Simple XGBoost: factors one-hot encoded, fixed shallow trees, natural class
# priors by default. Returns the fit and P(Revenue = TRUE) on test.
fit_xgb <- function(train, test, nrounds = par.xgb.rounds, threads = par.cores,
                    balanced = FALSE) {
  # balanced = TRUE: scale_pos_weight n_neg/n_pos (priors of 0.5), which inflates
  # the probabilities.
  # Probabilities are then inflated: rank them (AUC), don't read them as rates.
  spw <- if (balanced) sum(train$Revenue == "FALSE") /
    sum(train$Revenue == "TRUE") else 1
  mm <- function(d) model.matrix(~ . - 1, data = d[, !"Revenue"])
  x_train <- mm(train)
  x_test <- mm(test)
  d_train <- xgboost::xgb.DMatrix(x_train,
                                  label = as.numeric(train$Revenue == "TRUE"))
  fit <- xgboost::xgb.train(
    params = list(objective = "binary:logistic", eval_metric = "auc",
                  max_depth = 3, eta = 0.1, subsample = 0.8,
                  colsample_bytree = 0.8, scale_pos_weight = spw,
                  nthread = threads, seed = par.yyyy),
    data = d_train, nrounds = nrounds, verbose = 0
  )
  list(fit = fit, prob = as.numeric(predict(fit, x_test)))
}

# CV PR-AUC of one XGBoost parameter set. Takes plain matrices so it can run on
# parallel workers (DMatrix objects cannot be sent to other processes).
xgb_cv_score <- function(params, x_mat, y_lab, nrounds, nfold, seed) {
  set.seed(seed)  # same CV folds for every parameter set
  cv <- xgboost::xgb.cv(params = params,
                        data = xgboost::xgb.DMatrix(x_mat, label = y_lab),
                        nrounds = nrounds, nfold = nfold, stratified = TRUE,
                        verbose = 0)
  tail(as.data.frame(cv$evaluation_log)$test_aucpr_mean, 1)
}

# Simple XGBoost with the hyperparameters chosen from a grid. Each combination
# is scored by 5-fold stratified CV PR-AUC on train, in parallel, with the same
# fixed number of rounds and natural class priors, as in fit_xgb. The best
# combination is refit on all of train. Returns the fit, P(Revenue = TRUE) on
# test, the best parameters and the full grid with scores.
fit_xgb_tuned <- function(train, test, nrounds = par.xgb.rounds,
                          threads = par.cores, nfold = 5,
                          grid = as.data.table(expand.grid(
                            max_depth = c(2, 3, 4, 6),
                            eta = c(0.05, 0.1),
                            min_child_weight = c(1, 10),
                            subsample = c(0.7, 1)))) {
  grid <- copy(grid)
  mm <- function(d) model.matrix(~ . - 1, data = d[, !"Revenue"])
  x_train <- mm(train)
  y_train <- as.numeric(train$Revenue == "TRUE")
  make_params <- function(row, nthread) list(
    objective = "binary:logistic", eval_metric = "aucpr",
    max_depth = row$max_depth, eta = row$eta,
    min_child_weight = row$min_child_weight, subsample = row$subsample,
    colsample_bytree = 0.8,
    nthread = nthread, seed = par.yyyy
  )

  # One single-threaded CV per worker
  param_list <- lapply(seq_len(nrow(grid)),
                       function(i) make_params(grid[i], nthread = 1))
  cl <- parallel::makeCluster(min(threads, nrow(grid)))
  on.exit(parallel::stopCluster(cl), add = TRUE)
  scores <- parallel::parLapply(cl, param_list, xgb_cv_score, x_mat = x_train,
                                y_lab = y_train, nrounds = nrounds,
                                nfold = nfold, seed = par.yyyy)
  grid[, cv_aucpr := unlist(scores)]
  setorder(grid, -cv_aucpr)
  best <- grid[1]
  cat("XGB best CV PR-AUC", round(best$cv_aucpr, 4), "
")

  fit <- xgboost::xgb.train(
    params = make_params(best, nthread = threads),
    data = xgboost::xgb.DMatrix(x_train, label = y_train),
    nrounds = nrounds, verbose = 0
  )
  list(fit = fit, prob = as.numeric(predict(fit, mm(test))),
       best = best, grid = grid)
}

# Logistic regression with the same interface as the fit_* functions.
fit_lr <- function(train, test) {
  fit <- glm(Revenue ~ ., data = train, family = binomial())
  list(fit = fit, prob = as.numeric(predict(fit, newdata = test,
                                            type = "response")))
}

# Threshold with the highest F1 on out-of-fold predictions of fit_fun(train,
# test), a function returning list(prob = P(Revenue = TRUE) on test). Only train
# is used. Natural-scale probabilities are mostly far below 0.5, so a cutoff of
# 0.5 flags few sessions (high accuracy, low recall and F1); this finds the
# cutoff that balances precision and recall for each model.
f1_threshold <- function(train, fit_fun, nfold = 5,
                         grid = seq(0.01, 0.99, by = 0.005)) {
  set.seed(par.yyyy)
  folds <- caret::createFolds(train$Revenue, k = nfold)
  oof <- numeric(nrow(train))
  for (idx in folds) oof[idx] <- fit_fun(train[-idx], train[idx])$prob
  y <- train$Revenue == "TRUE"
  f1 <- sapply(grid, function(t) {
    tp <- sum(oof >= t & y)
    if (tp == 0) return(0)
    2 * tp / (sum(oof >= t) + sum(y))
  })
  cat("F1-optimal threshold", grid[which.max(f1)], "(out-of-fold F1",
      round(max(f1), 4), ")
")
  grid[which.max(f1)]
}

# K-means fitted on train dataset (test rows join the nearest train centroid)
fit_clusters <- function(train, test, cols, k, nstart = 25) {
  mu <- sapply(train[, ..cols], mean)
  s <- sapply(train[, ..cols], sd)
  z_train <- scale(as.matrix(train[, ..cols]), mu, s)
  z_test <- scale(as.matrix(test[, ..cols]), mu, s)
  km <- kmeans(z_train, centers = k, nstart = nstart, iter.max = 100)
  centers <- km$centers[order(-km$size), , drop = FALSE]
  nearest <- function(z) {
    d <- sapply(seq_len(k), function(j) rowSums(sweep(z, 2, centers[j, ])^2))
    factor(max.col(-d, ties.method = "first"), levels = seq_len(k))
  }
  list(centers = centers, z_train = z_train,
       train = nearest(z_train), test = nearest(z_test))
}

# Area under the precision-recall curve.
average_precision <- function(y, p) {
  y <- y[order(p, decreasing = TRUE)]
  sum((cumsum(y) / seq_along(y))[y]) / sum(y)
}

# Metrics, ROC and confusion matrix for predicted probabilities.
evaluate <- function(y, prob, label, threshold = 0.5) {
  pred <- prob >= threshold
  tp <- sum(pred & y)
  precision <- if (sum(pred) > 0) tp / sum(pred) else NA_real_
  recall <- tp / sum(y)
  roc_obj <- pROC::roc(y, prob, levels = c(FALSE, TRUE), direction = "<",
                       quiet = TRUE)

  list(
    label = label, prob = prob, roc = roc_obj,
    cm = table(Predicted = pred, Actual = y),
    metrics = data.table(
      model = label,
      roc_auc = as.numeric(pROC::auc(roc_obj)),
      pr_auc = average_precision(y, prob),
      precision = precision, recall = recall,
      f1 = 2 * precision * recall / (precision + recall),
      accuracy = mean(pred == y)
    )
  )
}

# One row of metrics per run, rounded.
results_table <- function(runs) {
  out <- rbindlist(lapply(runs, `[[`, "metrics"))
  out[, mean_prob := vapply(runs, function(r) mean(r$prob), numeric(1))]
  num_cols <- names(out)[sapply(out, is.numeric)]
  out[, (num_cols) := lapply(.SD, round, 4), .SDcols = num_cols]
  out[]
}

# Paired DeLong test for the AUC difference of two runs on the same test set.
delong_test <- function(run_a, run_b) {
  p <- pROC::roc.test(run_a$roc, run_b$roc, method = "delong",
                      paired = TRUE)$p.value
  cat(paste0("DeLong, ", run_a$label, " vs ", run_b$label, ": p = ",
             signif(p, 3)), "\n")
  invisible(p)
}

# ROC curves of several runs in one plot.
plot_roc <- function(runs, title) {
  roc_dt <- rbindlist(lapply(runs, function(r) data.table(
    model = r$label,
    fpr = 1 - r$roc$specificities,
    tpr = r$roc$sensitivities
  )))
  roc_dt[, model := factor(model, levels = names(runs))]
  ggplot(roc_dt, aes(x = fpr, y = tpr, colour = model)) +
    geom_line(linewidth = 0.8) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
    scale_colour_manual(values = setNames(par.col.cat[seq_along(runs)], names(runs))) +
    coord_equal() +
    labs(title = title, x = "False positive rate", y = "True positive rate",
         colour = NULL) +
    theme_minimal()
}

# Confusion matrices of several runs, one panel each.
plot_cm <- function(runs, title) {
  cm_long <- rbindlist(lapply(runs, function(r) {
    out <- as.data.table(r$cm)
    out[, model := r$label]
    out
  }))
  cm_long[, model := factor(model, levels = names(runs))]
  ggplot(cm_long, aes(x = Actual, y = Predicted, fill = N)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = N), colour = "grey20", size = 5) +
    scale_fill_gradient(low = par.col.grad["mid"], high = par.col.cat[1]) +
    facet_wrap(~ model) +
    labs(title = title, x = "Actual purchase", y = "Predicted purchase") +
    theme_minimal()
}

# Predicted probability distribution per run, one panel each, split by actual class.
plot_prob_dist <- function(runs, title, threshold = 0.5) {
  prob_dt <- rbindlist(lapply(runs, function(r) data.table(
    model = r$label,
    prob = r$prob,
    actual = factor(r$roc$response, levels = c(FALSE, TRUE),
                    labels = c("No purchase", "Purchase"))
  )))
  prob_dt[, model := factor(model, levels = names(runs))]
  ggplot(prob_dt, aes(x = prob, fill = actual)) +
    geom_histogram(bins = 50, position = "identity", alpha = 0.6) +
    geom_vline(xintercept = threshold, linetype = "dashed", colour = "grey40") +
    scale_fill_manual(values = setNames(par.col.cat[1:2], levels(prob_dt$actual))) +
    scale_y_log10() +
    facet_wrap(~ model) +
    labs(title = title, x = "Predicted purchase probability",
         y = "Count (log scale)", fill = NULL) +
    theme_minimal()
}

# Profit Evaluation --------------------------------

# Profit per 1000 sessions from targeting every session with prob >= threshold.
# cost is the cost of one targeted session relative to the gain from one buyer.
profit <- function(y, prob, threshold, cost) {
  target <- prob >= threshold
  1000 * sum(target * (y - cost)) / length(y)
}

# Profit for 3 targeting rules (cost-based threshold / default 0.5 / everyone).
profit_table <- function(runs, ratios) {
  rbindlist(lapply(runs, function(r) rbindlist(lapply(ratios, function(k) {
    y <- r$roc$response == "TRUE"
    data.table(model = r$label, ratio = paste0("1:", k),
               profit = round(profit(y, r$prob, 1 / k, 1 / k), 1),
               profit_at_0.5 = round(profit(y, r$prob, 0.5, 1 / k), 1),
               target_all = round(profit(y, r$prob, 0, 1 / k), 1))
  }))))
}

# Profit curves over thresholds.
plot_profit <- function(runs, ratios, title) {
  curve_dt <- rbindlist(lapply(runs, function(r) rbindlist(lapply(ratios, function(k) {
    y <- r$roc$response == "TRUE"
    thresholds <- seq(0.01, 0.99, by = 0.01)
    data.table(model = r$label, ratio = paste0("1:", k), cost = 1 / k,
               threshold = thresholds,
               profit = sapply(thresholds, function(t) profit(y, r$prob, t, 1 / k)))
  }))))
  curve_dt[, ratio := factor(ratio, levels = paste0("1:", ratios))]
  ggplot(curve_dt, aes(x = threshold, y = profit, colour = model)) +
    geom_line() +
    geom_hline(yintercept = 0, colour = "grey70") +
    geom_vline(data = unique(curve_dt[, .(ratio, cost)]), aes(xintercept = cost),
               linetype = "dotted") +
    scale_colour_manual(values = par.col.cat) +
    facet_wrap(~ ratio, scales = "free_y") +
    labs(title = title, x = "Threshold",
         y = "Expected profit per 1000 sessions", colour = NULL) +
    theme_minimal()
}

# Plot Saving --------------------------------------

plot_counter <- new.env()
plot_counter$n <- 0L

# Prints a plot and saves it to dir.plots as a PNG named after its title.
save_plot <- function(p, name = NULL, width = 12, height = 7) {
  print(p)
  if (is.null(name)) {
    name <- tryCatch(
      if (inherits(p, "patchwork")) p$patches$annotation$title else p$labels$title,
      error = function(e) NULL
    )
  }
  if (is.null(name)) name <- "plot"
  plot_counter$n <- plot_counter$n + 1L
  slug <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(name)))
  file <- file.path(dir.plots, sprintf("%02d_%s.png", plot_counter$n, slug))
  ggsave(file, p, width = width, height = height, dpi = 150, bg = "white")
  invisible(file)
}
