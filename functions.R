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
