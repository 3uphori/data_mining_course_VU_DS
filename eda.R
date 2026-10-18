# Loading Saved Working Data if Possible -----------
if (file.exists(dir.cleaned.dt)) load(dir.cleaned.dt)

# Page Category Shares -----------------------------
# Share of a session's pages, and of its time, spent on each page category.
# Sessions with no pages or no recorded time (single-page visits) get 0 for
# all three shares instead of 0 / 0
for (cols in list(c("Administrative", "Informational", "ProductRelated"),
                  c("Administrative_Duration", "Informational_Duration",
                    "ProductRelated_Duration"))) {
  total <- rowSums(dt[, ..cols])
  dt[, paste0(cols, "_pct") := lapply(.SD, function(x) {
    fifelse(total > 0, x / total, 0)
  }), .SDcols = cols]
}
pct_cols <- grep("_pct$", names(dt), value = TRUE)
# Shares sit next to the page columns, which keeps them together in the
# correlation and VIF matrices
setcolorder(dt, pct_cols, after = "ProductRelated_Duration")
rm(cols, total)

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

num_stats <- describe_num(dt[, ..num_cols])
print(num_stats[, lapply(.SD, round, 3), by = variable])

cat_stats <- describe_cat(dt[, ..cat_cols])
print(cat_stats)

# Descriptive Statistics by Revenue ----------------
# Rows of the same variable are kept together, Revenue = TRUE first
num_stats_rev <- dt[, describe_num(.SD), by = Revenue, .SDcols = num_cols]
print(num_stats_rev[order(variable, -Revenue),
                    lapply(.SD, round, 3), by = .(variable, Revenue)])

cat_stats_rev <- dt[, describe_cat(.SD), by = Revenue,
                    .SDcols = setdiff(cat_cols, "Revenue")]
setcolorder(cat_stats_rev, "variable")
print(cat_stats_rev[order(variable, -Revenue)])

# Rare Category Levels -----------------------------
# Levels holding less than par.rare of the sessions are too thin to learn
# from and may be missing from a train/test split
fct_cols <- names(dt)[sapply(dt, is.factor)]

lvl_stats <- rbindlist(lapply(fct_cols, function(col) {
  dt[, .(variable = col, n = .N, rev_pct = round(100 * mean(Revenue), 1)),
     by = .(level = as.character(get(col)))]
}))
lvl_stats[, share := n / nrow(dt)]
lvl_stats[, rare := share < par.rare]
setcolorder(lvl_stats, c("variable", "level"))

# Rare levels with their purchase rate, as binning merges them together
print(lvl_stats[rare == TRUE][order(variable, -n),
                              .(variable, level, n,
                                share_pct = round(100 * share, 2), rev_pct)])

# Shares are on a log scale so the rare levels stay visible, levels are
# sorted by share and the dashed line marks par.rare
print(wrap_plots(lapply(fct_cols, function(col) {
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

# Rare levels are binned into "Other" in dt itself, so all later plots and
# the models use the binned levels
dt[, (fct_cols) := lapply(.SD, bin_rare, threshold = par.rare),
   .SDcols = fct_cols]

print(data.table(
  variable      = fct_cols,
  levels_before = lvl_stats[, .N, by = variable][["N"]],
  levels_after  = sapply(dt[, ..fct_cols], nlevels),
  other_pct     = sapply(dt[, ..fct_cols],
                         function(x) round(100 * mean(x == "Other"), 2))
))

# Purchase Rate by Category Level ------------------
# Bars are scaled to 100%, so the blue part is the purchase rate of each
# (binned) level and the dashed line is the overall purchase rate
print(plot_share_by_revenue(
  dt, vis_col_vec, geom_bar(position = "fill"),
  "Purchase Rate by Visit Characteristics"
) & theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)))

print(plot_share_by_revenue(
  dt, tec_col_vec, geom_bar(position = "fill"),
  "Purchase Rate by Technical Variables"
))

# Distributions by Revenue -------------------------
print(plot_by_revenue(
  dt, int_col_vec,
  geom_histogram(bins = 30), "Number of Pages Visited"
))

print(plot_by_revenue(
  dt,
  dur_col_vec,
  geom_histogram(bins = 30), "Time Spent on Pages"
))

print(plot_by_revenue(
  dt, int_col_vec_pct,
  geom_histogram(bins = 30), "Share of Pages Visited per Category"
))

print(plot_by_revenue(
  dt, dur_col_vec_pct,
  geom_histogram(bins = 30), "Share of Time Spent per Category"
))

print(plot_by_revenue(
  dt, goo_col_vec,
  geom_histogram(bins = 30), "Google Analytics Metrics"
))

print(plot_by_revenue(
  dt, vis_col_vec,
  geom_bar(), "Visit Characteristics"
) & theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)))

print(plot_by_revenue(
  dt, tec_col_vec,
  geom_bar(), "Technical Variables"
))

# Boxplots by Revenue ------------------------------
# Boxes are horizontal, so the y axis carries no information
print(plot_by_revenue(
  dt, int_col_vec,
  geom_boxplot(), "Number of Pages Visited"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt,
  dur_col_vec,
  geom_boxplot(), "Time Spent on Pages"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt, int_col_vec_pct,
  geom_boxplot(), "Share of Pages Visited per Category"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt, dur_col_vec_pct,
  geom_boxplot(), "Share of Time Spent per Category"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt, goo_col_vec,
  geom_boxplot(), "Google Analytics Metrics"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

# Q-Q Plots by Revenue -----------------------------
# Normality check of the continuous variables plotted above
print(plot_qq_by_revenue(
  dt, int_col_vec, "Q-Q Plots of Number of Pages Visited"
))

print(plot_qq_by_revenue(
  dt, dur_col_vec, "Q-Q Plots of Time Spent on Pages"
))

print(plot_qq_by_revenue(
  dt, goo_col_vec, "Q-Q Plots of Google Analytics Metrics"
))

# Log-Transformed Distributions by Revenue ---------
# log(1 + x) is used since many values are 0. BounceRates and ExitRates are
# left out, as log(1 + x) barely changes values below 0.2, and so are the
# _pct shares, which are already bounded between 0 and 1
log_cols <- c("Administrative", "Informational", "ProductRelated",
              "Administrative_Duration", "Informational_Duration",
              "ProductRelated_Duration", "PageValues")
dt_log <- copy(dt)
dt_log[, (log_cols) := lapply(.SD, log1p), .SDcols = log_cols]

print(plot_by_revenue(
  dt_log, int_col_vec,
  geom_histogram(bins = 30), "Number of Pages Visited, log(1 + x)"
))

print(plot_by_revenue(
  dt_log,
  dur_col_vec,
  geom_histogram(bins = 30), "Time Spent on Pages, log(1 + x)"
))

print(plot_by_revenue(
  dt_log, "PageValues",
  geom_histogram(bins = 30), "Page Values, log(1 + x)"
))

print(plot_by_revenue(
  dt_log, int_col_vec,
  geom_boxplot(), "Number of Pages Visited, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt_log,
  c("Administrative_Duration", "Informational_Duration",
    "ProductRelated_Duration"),
  geom_boxplot(), "Time Spent on Pages, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt_log, "PageValues",
  geom_boxplot(), "Page Values, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_qq_by_revenue(
  dt_log, int_col_vec, "Q-Q Plots of Number of Pages Visited, log(1 + x)"
))

print(plot_qq_by_revenue(
  dt_log, dur_col_vec, "Q-Q Plots of Time Spent on Pages, log(1 + x)"
))

print(plot_qq_by_revenue(
  dt_log, "PageValues", "Q-Q Plots of Page Values, log(1 + x)"
))

# Histograms scaled to 100%, so the blue part is the purchase rate of each
# bin. Bins in the far tails hold few sessions, so their rates are noisy
print(plot_share_by_revenue(
  dt_log, int_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Number of Pages Visited, log(1 + x)"
))

print(plot_share_by_revenue(
  dt_log, dur_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Time Spent on Pages, log(1 + x)"
))

print(plot_share_by_revenue(
  dt_log, goo_col_vec,
  geom_histogram(bins = 20, position = "fill", na.rm = TRUE),
  "Purchase Rate by Google Analytics Metrics, PageValues as log(1 + x)"
))

# Non-Zero Distributions by Revenue ----------------
# Zeros are set to NA, so each variable keeps its own non-zero sessions.
# log(1 + x) is kept so the axes match the log-transformed plots above
dt_nz <- copy(dt)
dt_nz[, (log_cols) := lapply(.SD, function(x) fifelse(x > 0, log1p(x),
                                                      NA_real_)),
      .SDcols = log_cols]
# The _pct shares are not logged, but their zeros are dropped all the same
dt_nz[, (pct_cols) := lapply(.SD, function(x) fifelse(x > 0, x, NA_real_)),
      .SDcols = pct_cols]

# Share of sessions with a non-zero value (%), i.e. what the plots below keep
print(dcast(
  melt(dt[, lapply(.SD, function(x) round(100 * mean(x > 0), 1)),
          by = Revenue, .SDcols = log_cols], id.vars = "Revenue"),
  variable ~ Revenue
))

print(plot_by_revenue(
  dt_nz, int_col_vec,
  geom_histogram(bins = 30, na.rm = TRUE),
  "Number of Pages Visited, non-zero, log(1 + x)"
))

print(plot_by_revenue(
  dt_nz,
  dur_col_vec,
  geom_histogram(bins = 30, na.rm = TRUE),
  "Time Spent on Pages, non-zero, log(1 + x)"
))

print(plot_by_revenue(
  dt_nz, "PageValues",
  geom_histogram(bins = 30, na.rm = TRUE), "Page Values, non-zero, log(1 + x)"
))

print(plot_by_revenue(
  dt_nz, int_col_vec,
  geom_boxplot(na.rm = TRUE), "Number of Pages Visited, non-zero, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt_nz,
  dur_col_vec,
  geom_boxplot(na.rm = TRUE), "Time Spent on Pages, non-zero, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_by_revenue(
  dt_nz, "PageValues",
  geom_boxplot(na.rm = TRUE), "Page Values, non-zero, log(1 + x)"
) & theme(axis.title.y = element_blank(), axis.text.y = element_blank()))

print(plot_qq_by_revenue(
  dt_nz, int_col_vec,
  "Q-Q Plots of Number of Pages Visited, non-zero, log(1 + x)"
))

print(plot_qq_by_revenue(
  dt_nz, dur_col_vec, "Q-Q Plots of Time Spent on Pages, non-zero, log(1 + x)"
))

print(plot_qq_by_revenue(
  dt_nz, "PageValues", "Q-Q Plots of Page Values, non-zero, log(1 + x)"
))

# Pairwise Plots -----------------------------------
# Only the numeric columns are compared, with Revenue groups pooled
print(plot_pairs(dt, num_cols, "Pairwise Plots"))
print(plot_pairs(dt_log, num_cols, "Pairwise Plots, log(1 + x)"))
print(plot_pairs(dt_nz, num_cols, "Pairwise Plots, non-zero, log(1 + x)"))

# Correlation Matrix -------------------------------
cor_vars <- c(num_cols, "Revenue")
cor_mat <- cor(dt[, lapply(.SD, as.numeric), .SDcols = cor_vars])
# The matrix is mirrored across the diagonal, so only the lower half is kept
cor_mat[upper.tri(cor_mat, diag = TRUE)] <- NA

cor_long <- melt(as.data.table(cor_mat, keep.rownames = "var1"),
                 id.vars = "var1", variable.name = "var2", value.name = "r",
                 na.rm = TRUE)
cor_long[, var1 := factor(var1, levels = cor_vars)]

# Second panel holds only the high pairs, leaving the other cells blank
cor_long <- rbind(
  cor_long[, .(var1, var2, r, panel = "All Correlations")],
  cor_long[abs(r) > par.cor, .(var1, var2, r,
                               panel = paste0("High Correlations (|r| > ",
                                              par.cor, ")"))]
)

print(ggplot(cor_long, aes(x = var2, y = var1, fill = r)) +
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
# With one other predictor, VIF = 1 / (1 - r^2). Revenue is the response,
# so it is left out
vif_mat <- 1 / (1 - cor(dt[, ..num_cols])^2)
vif_mat[upper.tri(vif_mat, diag = TRUE)] <- NA

vif_long <- melt(as.data.table(vif_mat, keep.rownames = "var1"),
                 id.vars = "var1", variable.name = "var2",
                 value.name = "vif", na.rm = TRUE)
vif_long[, var1 := factor(var1, levels = num_cols)]

# Second panel holds only the high pairs, leaving the other cells blank
vif_long <- rbind(
  vif_long[, .(var1, var2, vif, panel = "All Pairs")],
  vif_long[vif > par.vif, .(var1, var2, vif,
                            panel = paste0("High VIF (VIF > ", par.vif, ")"))]
)

print(ggplot(vif_long, aes(x = var2, y = var1, fill = vif)) +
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
