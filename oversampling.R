# Oversampling helper: oversample(train) returns an oversampled copy of train.
# Use it on the training set only, never on the test set.
# Two methods are implemented:
# -  method = "smote"     SMOTE (smotefamily::SMOTE): adds synthetic purchases
#                         until the classes are roughly equal.
# -  method = "smoteenn"  SMOTE, then Edited Nearest Neighbours: drops every row
#                         whose nearest neighbours mostly have the other class.
# Call set.seed() before oversample() to make the result reproducible.

# install.packages("smotefamily")
# install.packages("class")  # ships with R, usually already installed

oversample <- function(train, target = "Revenue", method = c("smote", "smoteenn"),
                       k = 5, enn_k = 3) {
  method <- match.arg(method)

  dt <- as.data.table(train)
  labels <- dt[[target]]
  features <- dt[, setdiff(names(dt), target), with = FALSE]

  na_cols <- names(features)[sapply(features, anyNA)]
  if (length(na_cols) > 0) stop("SMOTE cannot handle NA, found in: ", paste(na_cols, collapse = ", "))

  # binary: logicals and integer columns holding only 0/1 (e.g. IsHolidaySeason)
  factor_cols <- names(features)[sapply(features, is.factor)]
  binary_cols <- names(features)[sapply(features, function(v)
    is.logical(v) || (is.integer(v) && all(v %in% c(0L, 1L))))]
  numeric_cols <- setdiff(names(features), c(factor_cols, binary_cols))
  factor_levels <- lapply(features[, ..factor_cols], levels)

  # SMOTE only works on numbers: one 0/1 column per factor level,
  # binary columns as 0/1, everything else as is.
  mat <- do.call(cbind, lapply(names(features), function(col) {
    if (col %in% factor_cols) {
      dummies <- sapply(factor_levels[[col]], function(l) as.numeric(features[[col]] == l))
      colnames(dummies) <- paste0(col, "=", factor_levels[[col]])
      dummies
    } else {
      single <- matrix(as.numeric(features[[col]]), ncol = 1)
      colnames(single) <- col
      single
    }
  }))

  # Standardise numeric columns so the large values (durations) don't decide
  # which rows count as neighbours. The 0/1 columns are left alone
  center <- setNames(rep(0, ncol(mat)), colnames(mat))
  spread <- setNames(rep(1, ncol(mat)), colnames(mat))
  center[numeric_cols] <- colMeans(mat[, numeric_cols, drop = FALSE])
  spread[numeric_cols] <- apply(mat[, numeric_cols, drop = FALSE], 2, sd)
  spread[is.na(spread) | spread == 0] <- 1
  scaled <- scale(mat, center = center, scale = spread)

  # dup_size = 0: add as many synthetic buyers as needed to balance the classes
  smote <- smotefamily::SMOTE(as.data.frame(scaled), as.character(labels),
                              K = k, dup_size = 0)
  new_labels <- smote$data$class
  new_mat <- as.matrix(smote$data[, names(smote$data) != "class"])
  colnames(new_mat) <- colnames(mat)

  # ENN: drop every row whose enn_k nearest neighbours mostly have another class
  if (method == "smoteenn") {
    neighbour_vote <- class::knn.cv(new_mat, factor(new_labels), k = enn_k)
    keep <- neighbour_vote == factor(new_labels)
    new_mat <- new_mat[keep, , drop = FALSE]
    new_labels <- new_labels[keep]
  }

  # back to the original scale
  new_mat <- sweep(sweep(new_mat, 2, spread, "*"), 2, center, "+")

  # Back to the original column types. A synthetic factor value takes the level
  # with the highest dummy value, i.e. the category of one of its two parents.
  result <- as.data.table(lapply(names(features), function(col) {
    if (col %in% factor_cols) {
      dummy_cols <- paste0(col, "=", factor_levels[[col]])
      best <- max.col(new_mat[, dummy_cols, drop = FALSE], ties.method = "first")
      factor(factor_levels[[col]][best], levels = factor_levels[[col]])
    } else if (col %in% binary_cols) {
      if (is.logical(features[[col]])) new_mat[, col] >= 0.5
      else as.integer(new_mat[, col] >= 0.5)
    } else if (is.integer(features[[col]])) {
      as.integer(round(new_mat[, col]))
    } else {
      new_mat[, col]
    }
  }))
  setnames(result, names(features))
  result[, (target) := factor(new_labels, levels = levels(labels))]
  setcolorder(result, names(dt))

  cat("oversample (", method, "): ", nrow(dt), " -> ", nrow(result), " rows, purchase rate ",
      round(mean(labels == "TRUE"), 3), " -> ", round(mean(result[[target]] == "TRUE"), 3),
      "\n", sep = "")
  result[]
}
