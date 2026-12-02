set.seed(par.yyyy)

train <- copy(split.eng$train)
test  <- copy(split.eng$test)
cols.cluster <- c("Administrative_Duration_Log1p", "Informational_Duration_Log1p",
                  "ProductRelated_Duration_Log1p")

clusters <- fit_clusters(train, test, cols.cluster, par.k)
train[, Cluster := clusters$train]
test[, Cluster := clusters$test]

cluster_profile <- train[, c(.(n = .N, purchase_rate = round(mean(Revenue == "TRUE"), 3)),
                             lapply(.SD, function(x) round(median(expm1(x))))),
                         keyby = Cluster, .SDcols = cols.cluster]
setnames(cluster_profile, cols.cluster, sub("_Log1p$", "", cols.cluster))
print(cluster_profile) # Cluster profiles (median seconds per page type)

profile_long <- melt(train, id.vars = "Cluster", measure.vars = cols.cluster)
save_plot(
  (ggplot(profile_long, aes(x = Cluster, y = value, fill = Cluster)) +
     geom_boxplot(outlier.size = 0.4) +
     facet_wrap(~ variable) +
     labs(y = "Duration, log(1 + x)")) +
    (ggplot(cluster_profile, aes(x = Cluster, y = purchase_rate, fill = Cluster)) +
       geom_col() +
       labs(y = "Purchase Rate")) +
    plot_layout(widths = c(3, 1)) +
    plot_annotation(title = "Session Clusters (train)") &
    scale_fill_manual(values = par.col.cat) &
    theme_minimal() &
    theme(legend.position = "none")
)

# Cluster added as a predictor to each engineered model
with_clusters <- function(fit_fun) function(tr, te) {
  cl <- fit_clusters(tr, te, cols.cluster, par.k)
  fit_fun(copy(tr)[, Cluster := cl$train], copy(te)[, Cluster := cl$test])
}
cluster_fits <- list(
  "EngineeredCluster" = fit_lr,
  "Tree EngineeredCluster" = fit_tree,
  "RF EngineeredCluster" = function(tr, te) fit_rf(tr, te, num_trees = par.trees),
  "XGB EngineeredCluster" = fit_xgb,
  "SVM EngineeredCluster" = function(tr, te) fit_svm(tr, te, cost = best_cost_eng)
)
cluster_runs <- lapply(names(cluster_fits), function(m) {
  prob <- cluster_fits[[m]](train, test)$prob
  # Cutoff with the best F1, chosen on train (clusters are refit inside each fold)
  th <- f1_threshold(split.eng$train, with_clusters(cluster_fits[[m]]))
  evaluate(test$Revenue == "TRUE", prob, m, threshold = th)
})
names(cluster_runs) <- names(cluster_fits)
print(results_table(cluster_runs))

rm(profile_long)
