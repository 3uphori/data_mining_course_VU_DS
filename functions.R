# Plots the distribution of each column in cols side by side, with
# Revenue = TRUE in the top row and Revenue = FALSE in the bottom row
plot_by_revenue <- function(dt, cols, geom, title) {
  plots <- lapply(cols, function(col) {
    ggplot(dt, aes(x = .data[[col]], fill = Revenue)) +
      geom +
      facet_grid(
        rows = vars(Revenue = factor(Revenue, levels = c(TRUE, FALSE))),
        scales = "free_y", labeller = label_both
      ) +
      scale_fill_manual(values = c("TRUE" = par.col.cat[1],
                                   "FALSE" = par.col.cat[2])) +
      theme_minimal() +
      theme(legend.position = "none") +
      labs(x = col, y = "Count")
  })
  wrap_plots(plots, nrow = 1) + plot_annotation(title = title)
}

# Share of sessions with Revenue = TRUE in each level (geom_bar) or bin
# (geom_histogram) of every column in cols; geom needs position = "fill".
# The dashed line is the overall purchase rate, so blue rising above it means
# that level or bin converts better than average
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

# Normal Q-Q plot of each column in cols, in the same layout as
# plot_by_revenue. Points on the dashed line follow a normal distribution;
# NAs are dropped
plot_qq_by_revenue <- function(dt, cols, title) {
  plots <- lapply(cols, function(col) {
    ggplot(dt, aes(sample = .data[[col]], colour = Revenue)) +
      stat_qq(size = 0.6, na.rm = TRUE) +
      stat_qq_line(colour = "grey30", linetype = "dashed", na.rm = TRUE) +
      facet_grid(
        rows = vars(Revenue = factor(Revenue, levels = c(TRUE, FALSE))),
        scales = "free_y", labeller = label_both
      ) +
      scale_colour_manual(values = c("TRUE" = par.col.cat[1],
                                     "FALSE" = par.col.cat[2])) +
      theme_minimal() +
      theme(legend.position = "none", plot.title = element_text(size = 10)) +
      labs(title = col, x = "Theoretical Quantiles", y = "Sample Quantiles")
  })
  wrap_plots(plots, nrow = 1) + plot_annotation(title = title)
}

# Pairwise plot of every column in cols with all sessions pooled: scatter plots
# below the diagonal, densities on it and correlations above it. NAs are
# dropped pair by pair, so each panel uses the rows where both columns exist
plot_pairs <- function(dt, cols, title) {
  ggpairs(
    dt, columns = cols, title = title, progress = FALSE,
    columnLabels = gsub("_", " ", cols),
    labeller = label_wrap_gen(width = 12),
    lower = list(continuous = wrap("points", colour = par.col.cat[3],
                                   alpha = 0.15, size = 0.4, na.rm = TRUE)),
    diag  = list(continuous = wrap("densityDiag", colour = par.col.cat[3],
                                   na.rm = TRUE)),
    upper = list(continuous = wrap("cor", size = 2.5, na.rm = TRUE))
  ) +
    theme_minimal() +
    theme(strip.text = element_text(size = 7),
          axis.text = element_text(size = 6),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))
}

# Merges the levels of factor x that hold less than threshold of the rows into
# one "Other" level, placed last. An existing "Other" level is merged as well
bin_rare <- function(x, threshold) {
  rare <- names(which(prop.table(table(x)) < threshold))
  if (length(rare) == 0) return(x)
  levels(x)[levels(x) %in% rare] <- "Other"
  factor(x, levels = c(setdiff(levels(x), "Other"), "Other"))
}

# Descriptive statistics for every (numeric) column of dt, one row per column
describe_num <- function(dt) {
  data.table(
    variable = factor(names(dt), levels = names(dt)),
    mean     = sapply(dt, mean),
    median   = sapply(dt, median),
    mode     = sapply(dt, function(x) as.numeric(names(which.max(table(x))))),
    sd       = sapply(dt, sd),
    min      = sapply(dt, min),
    max      = sapply(dt, max),
    range    = sapply(dt, function(x) max(x) - min(x)),
    q1       = sapply(dt, quantile, 0.25),
    q3       = sapply(dt, quantile, 0.75),
    iqr      = sapply(dt, IQR)
  )
}

# Descriptive statistics for every (categorical) column of dt, one row per
# column; only the mode is meaningful for categorical data
describe_cat <- function(dt) {
  data.table(
    variable = factor(names(dt), levels = names(dt)),
    n_levels = sapply(dt, uniqueN),
    mode     = sapply(dt, function(x) names(which.max(table(x)))),
    mode_pct = sapply(dt, function(x) round(100 * max(prop.table(table(x))), 1))
  )
}
