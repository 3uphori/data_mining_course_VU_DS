# Plots every engineered variable's distribution for the original, SMOTE and
# SMOTEENN training sets, to check what oversampling does to each variable.
# Needs main.R run down to "Model Setup" (split.eng and the colour palette).
source("oversampling.R")

train <- split.eng$train
set.seed(par.yyyy)
train.smote <- repair_engineered(oversample(train, method = "smote"))
set.seed(par.yyyy)
train.smoteenn <- repair_engineered(oversample(train, method = "smoteenn"))

sets <- list(Original = train, SMOTE = train.smote, SMOTEENN = train.smoteenn)
all_sets <- rbindlist(sets, idcol = "Dataset")
all_sets[, Dataset := factor(Dataset, levels = names(sets))]

# Logical and 0/1 columns (e.g. Weekend, IsHolidaySeason) are shown as categories.
vars <- setdiff(names(train), "Revenue")
binary_vars <- vars[sapply(train[, ..vars], function(v)
  is.logical(v) || (is.integer(v) && all(v %in% c(0L, 1L))))]
all_sets[, (binary_vars) := lapply(.SD, as.factor), .SDcols = binary_vars]
cat_vars <- vars[sapply(all_sets[, ..vars], is.factor)]
num_vars <- setdiff(vars, cat_vars)
set_cols <- setNames(par.col.cat[seq_along(sets)], names(sets))

# One row per variable, with one panel per dataset (Original | SMOTE | SMOTEENN).
# Panels of a variable share the y axis, so heights are directly comparable.
dataset_panels <- function(p) {
  p + facet_wrap(~ Dataset, nrow = 1) +
    scale_fill_manual(values = set_cols, guide = "none") +
    theme_minimal()
}

# Share of rows per level.
plot_cat_variable <- function(dt, col) {
  dataset_panels(
    ggplot(dt, aes(x = .data[[col]], fill = Dataset)) +
      geom_bar(aes(y = after_stat(prop), group = Dataset)) +
      scale_y_continuous(labels = label_percent()) +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
      labs(x = col, y = "Share of rows")
  )
}

# Share of rows per bin. Skewed variables (counts, durations) use a log-like x axis.
plot_num_variable <- function(dt, col) {
  p <- ggplot(dt, aes(x = .data[[col]], fill = Dataset)) +
    geom_histogram(aes(y = after_stat(count / sum(count))), bins = 40) +
    scale_y_continuous(labels = label_percent()) +
    labs(x = col, y = "Share of rows")
  if (max(dt[[col]], na.rm = TRUE) > 20) {
    p <- p + scale_x_continuous(
      transform = pseudo_log_trans(base = 10),
      breaks = c(0, 1, 10, 100, 1000, 10000), labels = label_comma())
  }
  dataset_panels(p)
}

# Stacks up to per_page variables (one row each) into one figure.
plot_variables <- function(dt, cols, plot_one, title) {
  wrap_plots(lapply(cols, function(col) plot_one(dt, col)), ncol = 1) +
    plot_annotation(title = title)
}

# SMOTE only creates buyers, so the buyers-only view shows its effect best.
subsets <- list(
  "all rows" = all_sets,
  "Revenue = TRUE rows only" = all_sets[Revenue == "TRUE"]
)
per_page <- 4
pages <- function(cols) split(cols, ceiling(seq_along(cols) / per_page))
for (s in names(subsets)) {
  for (kind in c("Categorical", "Numeric")) {
    cols <- if (kind == "Categorical") cat_vars else num_vars
    plot_one <- if (kind == "Categorical") plot_cat_variable else plot_num_variable
    for (i in seq_along(pages(cols))) {
      save_plot(plot_variables(subsets[[s]], pages(cols)[[i]], plot_one,
                               paste0(kind, " variables ", i, ": original vs SMOTE vs SMOTEENN (", s, ")")),
                height = 3.2 * length(pages(cols)[[i]]))
    }
  }
}
