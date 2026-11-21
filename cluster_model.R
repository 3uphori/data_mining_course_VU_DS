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

fit <- glm(Revenue ~ ., data = train, family = binomial())
test_prob <- predict(fit, newdata = test, type = "response")

cluster_run <- evaluate(test$Revenue == "TRUE", test_prob, "EngineeredCluster")
print(cluster_run$metrics)
print(cluster_run$cm)

rm(profile_long)
