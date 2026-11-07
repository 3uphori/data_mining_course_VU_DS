# Feature Groups ----------------------------------

# main.R supplies cleaned, engineered dt. Do not reload the cleaned snapshot.
pct_cols <- grep("_pct$", names(dt), value = TRUE)

# Descriptive Statistics ---------------------------

num_cols <- names(dt)[sapply(dt, is.numeric)]
cat_cols <- setdiff(names(dt), num_cols)
int_col_vec <- c("Administrative", "Informational", "ProductRelated")
dur_col_vec <- c("Administrative_Duration", "Informational_Duration", "ProductRelated_Duration")
int_col_vec_pct <- c("Administrative_pct", "Informational_pct", "ProductRelated_pct")
dur_col_vec_pct <- c("Administrative_Duration_pct", "Informational_Duration_pct", "ProductRelated_Duration_pct")
goo_col_vec <- c("BounceRates", "ExitRates", "PageValues")
vis_col_vec <- c("SpecialDay", "Month", "Weekend", "VisitorType", "TrafficType")
tec_col_vec <- c("OperatingSystems", "Browser", "Region")

total_col_vec <- c("TotalPages", "TotalPageDuration")
avg_col_vec <- c(
  "Administrative_AvgDuration", "Informational_AvgDuration",
  "ProductRelated_AvgDuration", "AvgDurationPerPage"
)
season_col_vec <- c("Season", "IsHolidaySeason")
indicator_col_vec <- c("HasAdministrative", "HasInformational", "HasPageValues")
total_log_col_vec <- paste0(total_col_vec, "_Log1p")

num_stats <- describe_num(dt[, ..num_cols])
print(num_stats[, lapply(.SD, round, 3), by = variable])
cat_stats <- describe_cat(dt[, ..cat_cols])
print(cat_stats)
cat("Sessions:", nrow(dt), " purchase rate:", mean(dt$Revenue), "\n")

# Descriptive Statistics by Revenue ----------------

num_stats_rev <- dt[, describe_num(.SD), by = Revenue, .SDcols = num_cols]
print(num_stats_rev[order(variable, -Revenue),
                    lapply(.SD, round, 3), by = .(variable, Revenue)])
cat_stats_rev <- dt[, describe_cat(.SD), by = Revenue,
                    .SDcols = setdiff(cat_cols, "Revenue")]
setcolorder(cat_stats_rev, "variable")
print(cat_stats_rev[order(variable, -Revenue)])

# Level counts and Wilson intervals make sparse purchase rates interpretable.
rate_cols <- c(vis_col_vec, tec_col_vec, season_col_vec,
               indicator_col_vec, "CategoriesVisited")
level_rates <- rbindlist(lapply(rate_cols, function(col) {
  result <- dt[, .(n = .N, purchases = sum(Revenue)),
               by = .(level = as.character(get(col)))]
  result[, variable := col]
  result
}))
level_rates[, `:=`(rate = purchases / n,
                   lower = (purchases / n + 1.96^2 / (2 * n) -
                            1.96 * sqrt((purchases / n) * (1 - purchases / n) / n +
                                        1.96^2 / (4 * n^2))) / (1 + 1.96^2 / n),
                   upper = (purchases / n + 1.96^2 / (2 * n) +
                            1.96 * sqrt((purchases / n) * (1 - purchases / n) / n +
                                        1.96^2 / (4 * n^2))) / (1 + 1.96^2 / n))]
print(level_rates[order(variable, level)])

# Rare Category Levels -----------------------------

fct_cols <- names(dt)[sapply(dt, is.factor)]
lvl_stats <- rbindlist(lapply(fct_cols, function(col) {
  dt[, .(variable = col, n = .N, rev_pct = round(100 * mean(Revenue), 1)),
     by = .(level = as.character(get(col)))]
}))
lvl_stats[, share := n / nrow(dt)]
lvl_stats[, rare := share < par.rare]
setcolorder(lvl_stats, c("variable", "level"))
print(lvl_stats[rare == TRUE][order(variable, -n),
                              .(variable, level, n,
                                share_pct = round(100 * share, 2), rev_pct)])

save_plot(wrap_plots(lapply(fct_cols, function(col) {
  lvl <- lvl_stats[variable == col][order(-share)]
  ggplot(lvl, aes(x = factor(level, levels = level), y = share,
                  colour = factor(rare, levels = c(FALSE, TRUE)))) +
    geom_point(size = 2, show.legend = TRUE) +
    geom_hline(yintercept = par.rare, linetype = "dashed", colour = "grey30") +
    scale_y_log10(labels = label_percent(drop0trailing = TRUE)) +
    scale_colour_manual(values = c("FALSE" = par.col.cat[3],
                                   "TRUE" = par.col.cat[5]),
                        labels = c("No", "Yes"), drop = FALSE) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
    labs(x = col, y = "Share of Sessions", colour = "Rare Level")
}), guides = "collect") +
  plot_annotation(title = paste0("Category Level Shares (rare below ",
                                 percent(par.rare), ")")))

# Bin rare factor levels into Other in dt.
dt[, (fct_cols) := lapply(.SD, bin_rare, threshold = par.rare),
   .SDcols = fct_cols]
print(data.table(
  variable = fct_cols,
  levels_before = lvl_stats[, .N, by = variable][["N"]],
  levels_after = sapply(dt[, ..fct_cols], nlevels),
  other_pct = sapply(dt[, ..fct_cols],
                     function(x) round(100 * mean(x == "Other"), 2))
))

# Purchase Rate by Category Level ------------------

save_plot(plot_share_by_revenue(
  dt, vis_col_vec, geom_bar(position = "fill"),
  "Purchase Rate by Visit Characteristics"
) & theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)))
save_plot(plot_share_by_revenue(
  dt, tec_col_vec, geom_bar(position = "fill"),
  "Purchase Rate by Technical Variables"
))

# Distributions by Revenue -------------------------

save_plot(plot_by_revenue(
  dt, int_col_vec,
  geom_histogram(bins = 30), "Number of Pages Visited"
))

save_plot(plot_by_revenue(
  dt, dur_col_vec,
  geom_histogram(bins = 30), "Time Spent on Pages"
))

save_plot(plot_by_revenue(
  dt, int_col_vec_pct,
  geom_histogram(bins = 30), "Share of Pages Visited per Category"
))

save_plot(plot_by_revenue(
  dt, dur_col_vec_pct,
  geom_histogram(bins = 30), "Share of Time Spent per Category"
))

save_plot(plot_by_revenue(
  dt, goo_col_vec,
  geom_histogram(bins = 30), "Google Analytics Metrics"
))

save_plot(plot_by_revenue(
  dt, vis_col_vec, geom_bar(), "Visit Characteristics"
) & theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)))
save_plot(plot_by_revenue(dt, tec_col_vec, geom_bar(), "Technical Variables"))

# Boxplots by Revenue ------------------------------

save_plot(plot_by_revenue(
  dt, int_col_vec,
  geom_boxplot(), "Number of Pages Visited"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt, dur_col_vec,
  geom_boxplot(), "Time Spent on Pages"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt, int_col_vec_pct,
  geom_boxplot(), "Share of Pages Visited per Category"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt, dur_col_vec_pct,
  geom_boxplot(), "Share of Time Spent per Category"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt, goo_col_vec,
  geom_boxplot(), "Google Analytics Metrics"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

# Q-Q Plots by Revenue -----------------------------

save_plot(plot_qq_by_revenue(
  dt, int_col_vec, "Q-Q Plots of Number of Pages Visited"
))

save_plot(plot_qq_by_revenue(
  dt, dur_col_vec, "Q-Q Plots of Time Spent on Pages"
))

save_plot(plot_qq_by_revenue(
  dt, goo_col_vec, "Q-Q Plots of Google Analytics Metrics"
))

# Log-Transformed Distributions by Revenue ---------

# Copies change the original plotting columns only; dt retains raw values
# and the separately named _Log1p features created for modeling.
log_cols <- c("Administrative", "Informational", "ProductRelated",
              "Administrative_Duration", "Informational_Duration",
              "ProductRelated_Duration", "PageValues")
dt_log <- copy(dt)
dt_log[, (log_cols) := lapply(.SD, log1p), .SDcols = log_cols]

save_plot(plot_by_revenue(
  dt_log, int_col_vec,
  geom_histogram(bins = 30), "Number of Pages Visited, log(1 + x)"
))

save_plot(plot_by_revenue(
  dt_log, dur_col_vec,
  geom_histogram(bins = 30), "Time Spent on Pages, log(1 + x)"
))

save_plot(plot_by_revenue(
  dt_log, "PageValues",
  geom_histogram(bins = 30), "Page Values, log(1 + x)"
))

save_plot(plot_by_revenue(
  dt_log, int_col_vec,
  geom_boxplot(), "Number of Pages Visited, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt_log, dur_col_vec,
  geom_boxplot(), "Time Spent on Pages, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt_log, "PageValues",
  geom_boxplot(), "Page Values, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_qq_by_revenue(
  dt_log, int_col_vec, "Q-Q Plots of Number of Pages Visited, log(1 + x)"
))

save_plot(plot_qq_by_revenue(
  dt_log, dur_col_vec, "Q-Q Plots of Time Spent on Pages, log(1 + x)"
))

save_plot(plot_qq_by_revenue(
  dt_log, "PageValues", "Q-Q Plots of Page Values, log(1 + x)"
))

# Purchase rates within bins; rates in sparse tail bins are noisy.
save_plot(plot_share_by_revenue(
  dt_log, int_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Number of Pages Visited, log(1 + x)"
))
save_plot(plot_share_by_revenue(
  dt_log, dur_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Time Spent on Pages, log(1 + x)"
))
save_plot(plot_share_by_revenue(
  dt_log, goo_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Google Analytics Metrics, PageValues as log(1 + x)"
))

# Non-Zero Distributions by Revenue ----------------

# Each variable retains its own positive observations; dt is unchanged.
dt_nz <- copy(dt)
dt_nz[, (log_cols) := lapply(.SD, function(x) fifelse(x > 0, log1p(x), NA_real_)),
      .SDcols = log_cols]
dt_nz[, (pct_cols) := lapply(.SD, function(x) fifelse(x > 0, x, NA_real_)),
      .SDcols = pct_cols]
print(dcast(
  melt(dt[, lapply(.SD, function(x) round(100 * mean(x > 0), 1)),
          by = Revenue, .SDcols = log_cols], id.vars = "Revenue"),
  variable ~ Revenue
))

save_plot(plot_by_revenue(
  dt_nz, int_col_vec,
  geom_histogram(bins = 30, na.rm = TRUE), "Number of Pages Visited, non-zero, log(1 + x)"
))

save_plot(plot_by_revenue(
  dt_nz, dur_col_vec,
  geom_histogram(bins = 30, na.rm = TRUE), "Time Spent on Pages, non-zero, log(1 + x)"
))

save_plot(plot_by_revenue(
  dt_nz, "PageValues",
  geom_histogram(bins = 30, na.rm = TRUE), "Page Values, non-zero, log(1 + x)"
))

save_plot(plot_by_revenue(
  dt_nz, int_col_vec,
  geom_boxplot(na.rm = TRUE), "Number of Pages Visited, non-zero, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt_nz, dur_col_vec,
  geom_boxplot(na.rm = TRUE), "Time Spent on Pages, non-zero, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_by_revenue(
  dt_nz, "PageValues",
  geom_boxplot(na.rm = TRUE), "Page Values, non-zero, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

save_plot(plot_qq_by_revenue(
  dt_nz, int_col_vec, "Q-Q Plots of Number of Pages Visited, non-zero, log(1 + x)"
))

save_plot(plot_qq_by_revenue(
  dt_nz, dur_col_vec, "Q-Q Plots of Time Spent on Pages, non-zero, log(1 + x)"
))

save_plot(plot_qq_by_revenue(
  dt_nz, "PageValues", "Q-Q Plots of Page Values, non-zero, log(1 + x)"
))

# Engineered Features by Revenue -------------------

# Frequencies and purchase rates by season and holiday-period flag.
save_plot(plot_by_revenue(
  dt, season_col_vec,
  geom_bar(), "Season and Holiday Period"
))

save_plot(plot_share_by_revenue(
  dt, season_col_vec,
  geom_bar(position = "fill"),
  "Purchase Rate by Season and Holiday Period"
))

save_plot(plot_share_by_revenue(
  dt, indicator_col_vec, geom_bar(position = "fill"),
  "Purchase Rate by Engineered Indicators"
))

save_plot(plot_by_revenue(
  dt, "CategoriesVisited",
  geom_bar(), "Number of Page Categories Visited"
))

save_plot(plot_share_by_revenue(
  dt, "CategoriesVisited",
  geom_bar(position = "fill"),
  "Purchase Rate by Number of Page Categories Visited"
))

# Session totals in their original units.
save_plot(plot_by_revenue(
  dt, total_col_vec,
  geom_histogram(bins = 30, na.rm = TRUE),
  "Total Pages and Total Duration"
))

save_plot(plot_by_revenue(
  dt, total_col_vec,
  geom_boxplot(na.rm = TRUE),
  "Total Pages and Total Duration"
) & theme(axis.title.y = element_blank(),
          axis.text.y = element_blank()))

# Use the log features already created by feature_engineering.R.
save_plot(plot_by_revenue(
  dt, total_log_col_vec,
  geom_histogram(bins = 30, na.rm = TRUE),
  "Total Pages and Total Duration, log(1 + x)"
))

save_plot(plot_by_revenue(
  dt, total_log_col_vec,
  geom_boxplot(na.rm = TRUE),
  "Total Pages and Total Duration, log(1 + x)"
) & theme(axis.title.y = element_blank(),
          axis.text.y = element_blank()))

save_plot(plot_share_by_revenue(
  dt, total_log_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Session Totals, log(1 + x)"
))

# Undefined averages are omitted separately for each variable.
# Zero durations remain included when the corresponding page count is positive.
save_plot(plot_by_revenue(
  dt, avg_col_vec,
  geom_histogram(bins = 30, na.rm = TRUE),
  "Average Duration per Page"
))

save_plot(plot_by_revenue(
  dt, avg_col_vec,
  geom_boxplot(na.rm = TRUE),
  "Average Duration per Page"
) & theme(axis.title.y = element_blank(),
          axis.text.y = element_blank()))

save_plot(plot_share_by_revenue(
  dt, avg_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Average Duration per Page"
))

# Month and its derived indicators are included in summaries and plots above.

# Pairwise Plots -----------------------------------

# Exclude appended log versions from matrices to avoid repeating the same
# transformed features. Numeric summaries above still include all features.
pair_cols <- setdiff(num_cols, grep("_Log1p$", names(dt), value = TRUE))
#save_plot(plot_pairs(dt, pair_cols, "Pairwise Plots"))
#save_plot(plot_pairs(dt_log, pair_cols, "Pairwise Plots, selected columns log(1 + x)"))
#save_plot(plot_pairs(dt_nz, pair_cols, "Pairwise Plots, selected columns non-zero and log(1 + x)"))

# Correlation Matrix -------------------------------

cor_vars <- c(pair_cols, "Revenue")
# Undefined average durations are omitted pair by pair.
cor_mat <- cor(dt[, lapply(.SD, as.numeric), .SDcols = cor_vars],
               use = "pairwise.complete.obs")
cor_mat[upper.tri(cor_mat, diag = TRUE)] <- NA
cor_long <- melt(as.data.table(cor_mat, keep.rownames = "var1"),
                 id.vars = "var1", variable.name = "var2", value.name = "r",
                 na.rm = TRUE)
cor_long[, var1 := factor(var1, levels = cor_vars)]
cor_long <- rbind(
  cor_long[, .(var1, var2, r, panel = "All Correlations")],
  cor_long[abs(r) > par.cor, .(var1, var2, r,
                               panel = paste0("High Correlations (|r| > ",
                                              par.cor, ")"))]
)
save_plot(ggplot(cor_long, aes(x = var2, y = var1, fill = r)) +
        geom_tile(color = "white") +
        geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
        scale_fill_gradientn(colours = par.col.grad, limits = c(-1, 1)) +
        scale_y_discrete(limits = rev) +
        facet_wrap(~ panel) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
              panel.grid = element_blank()) +
        labs(x = NULL, y = NULL, title = "Correlation Matrix"))

# Pairwise VIF Matrix ------------------------------

# Pairwise VIF does not detect dependencies involving several predictors.
# Revenue is the response and is excluded.
vif_mat <- 1 / (1 - cor(dt[, ..pair_cols], use = "pairwise.complete.obs")^2)
vif_mat[upper.tri(vif_mat, diag = TRUE)] <- NA
vif_long <- melt(as.data.table(vif_mat, keep.rownames = "var1"),
                 id.vars = "var1", variable.name = "var2",
                 value.name = "vif", na.rm = TRUE)
vif_long[, var1 := factor(var1, levels = pair_cols)]
vif_long <- rbind(
  vif_long[, .(var1, var2, vif, panel = "All Pairs")],
  vif_long[vif > par.vif, .(var1, var2, vif,
                            panel = paste0("High VIF (VIF > ", par.vif, ")"))]
)
save_plot(ggplot(vif_long, aes(x = var2, y = var1, fill = vif)) +
        geom_tile(color = "white") +
        geom_text(aes(label = sprintf("%.2f", vif)), size = 3) +
        scale_fill_gradient(low = par.col.grad[["mid"]],
                            high = par.col.grad[["high"]], limits = c(1, NA)) +
        scale_y_discrete(limits = rev) +
        facet_wrap(~ panel) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
              panel.grid = element_blank()) +
        labs(x = NULL, y = NULL, fill = "VIF", title = "Pairwise VIF Matrix"))
