# Month Features ----------------------------------

month_index <- match(as.character(dt$Month), month.abb)

dt[, Season := factor(
  c("Winter", "Winter", "Spring", "Spring", "Spring", "Summer",
    "Summer", "Summer", "Autumn", "Autumn", "Autumn", "Winter")[month_index],
  levels = c("Winter", "Spring", "Summer", "Autumn")
)]

dt[, IsHolidaySeason := as.integer(month_index %in% c(11, 12))]
dt[is.na(month_index), IsHolidaySeason := NA_integer_]

# Total Pages and Duration -------------------------

count_cols <- c("Administrative", "Informational", "ProductRelated")
duration_cols <- c("Administrative_Duration", "Informational_Duration",
                   "ProductRelated_Duration")

dt[, TotalPages := rowSums(.SD), .SDcols = count_cols]
dt[, TotalPageDuration := rowSums(.SD), .SDcols = duration_cols]

# Number of Page Categories Visited --------------

dt[, CategoriesVisited := rowSums(.SD > 0), .SDcols = count_cols]
dt[, HasAdministrative := Administrative > 0]
dt[, HasInformational := Informational > 0]
dt[, HasPageValues := PageValues > 0]

# Page Category Shares ----------------------------

# Preserve the existing _pct names and zero-total convention.
# Shares are proportions between 0 and 1. Missing totals remain NA.
for (cols in list(count_cols, duration_cols)) {
  total <- rowSums(dt[, ..cols])
  dt[, paste0(cols, "_pct") := lapply(.SD, function(x) {
    fifelse(total > 0, x / total, 0)
  }), .SDcols = cols]
}

pct_cols <- paste0(c(count_cols, duration_cols), "_pct")
setcolorder(dt, pct_cols, after = "ProductRelated_Duration")

# Average Duration per Page ------------------------

# Undefined averages remain NA when there are no pages.
for (i in seq_along(count_cols)) {
  dt[, (paste0(count_cols[i], "_AvgDuration")) :=
       fifelse(get(count_cols[i]) > 0,
               get(duration_cols[i]) / get(count_cols[i]), NA_real_)]
}

dt[, AvgDurationPerPage := fifelse(
  TotalPages > 0, TotalPageDuration / TotalPages, NA_real_
)]

# Log Transformations -----------------------------

# Add modeling features without replacing the original values.
log_feature_cols <- c(count_cols, duration_cols,
                      "TotalPages", "TotalPageDuration", "PageValues")
for (col in log_feature_cols) {
  if (any(dt[[col]] < 0, na.rm = TRUE)) {
    stop("Expected nonnegative values for log1p: ", col)
  }
  dt[, (paste0(col, "_Log1p")) := log1p(get(col))]
}

rm(month_index, count_cols, duration_cols, cols, total, i, col,
   log_feature_cols)
