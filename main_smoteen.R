# main2.R: same as main.R, but every model is trained on SMOTEENN-resampled
# training data. Compare its output (graphs/main2_smoteenn) with main.R's
# (graphs/main). The test set is never resampled.
# How: par.resample is set below; every fit_* function in functions.R calls
# resample_train() on its training data, also inside the F1-threshold folds,
# and rescales the probabilities to the real purchase rate (correct_prior()).

# Library Loading -------------------------------
library(data.table)
library(ggplot2)
library(scales)
library(patchwork)
library(GGally)
library(corrplot)
library(ranger)
library(xgboost)
library(LiblineaR)

# Global Parameter Declaration ------------------
par.yyyy <- 2025
par.boot <- 1000                   # boot samples
par.cores <- 4
par.trees <- 1000                  # trees per random forest
par.cor <- 0.4                     # |r| above which a correlation counts as high
par.vif <- 5                       # VIF above which multicollinearity counts as high
par.rare <- 0.01                   # share of sessions below which a category level is binned
par.xgb.rounds <- 1000              # boosting rounds for XGBoost
par.k <- 4                         # number of session clusters (based on literature review)
par.ratios <- c(2, 5, 10, 20, 50)  # cost:gain ratios for the profit evaluation
par.resample <- function(train) {  # SMOTEENN on every training set (oversampling.R)
  set.seed(par.yyyy)
  oversample(train, method = "smoteenn")
}

# Colour palettes used by all charts, edit the hex codes to restyle them
par.col.cat <- c(
  "#78003F",  # also represents Revenue = TRUE
  "#414141",  # also represents Revenue = FALSE
  "#DCDCDC",
  "#E64164",
  "#02487f",
  "#901a1e"
)
par.col.grad <- c(
  low  = "#414141",
  mid  = "#DCDCDC",
  high = "#78003F"
)

dir.dt <- "online_shoppers_intention.csv"
dir.cleaned.dt <- "data_cleaned.RData"
dir.plots <- "graphs/main2_smoteenn"  # main.R saves to graphs/main
dir.create(dir.plots, showWarnings = FALSE, recursive = TRUE)

# Custom Function Declaration -------------------
source("functions.R")
source("oversampling.R")

# Dataset sourcing ------------------------------
original_data_copy <- fread(dir.dt)
dt <- copy(original_data_copy)

# Data Cleaning ---------------------------------
source("data_cleaning.R")

# Feature Engineering --------------------------
source("feature_engineering.R")

# Exploratory Data Analysis ---------------------
# Skipped: resampling does not change the EDA, see main.R (graphs/main).
# source("eda.R")

# Model Setup -----------------------------------
# Original columns only
cols.original <- c(
  "Administrative", "Administrative_Duration", "Informational",
  "Informational_Duration", "ProductRelated", "ProductRelated_Duration",
  "BounceRates", "ExitRates", "SpecialDay", "Month",
  "OperatingSystems", "Browser", "Region", "TrafficType", "VisitorType",
  "Weekend", "Revenue"
)
# Engineered features. Season and IsHolidaySeason replace Month.
cols.eng <- c(
  "Administrative_Log1p", "Administrative_Duration_Log1p", "Informational_Log1p",
  "Informational_Duration_Log1p", "ProductRelated_Log1p",
  "ProductRelated_Duration_Log1p", "BounceRates", "ExitRates",
  "SpecialDay", "Season", "IsHolidaySeason",
  "OperatingSystems", "Browser",
  "Region", "TrafficType", "VisitorType", "Weekend", "HasAdministrative",
  "HasInformational", "CategoriesVisited",
  "AvgDurationPerPage", "Revenue"
)

# One stratified split on Revenue, shared by every model
set.seed(par.yyyy)
split.idx <- caret::createDataPartition(factor(dt$Revenue), p = 0.8, list = FALSE)
split.original <- make_split(dt, cols.original, split.idx)
split.eng <- make_split(dt, cols.eng, split.idx)

# Model Building --------------------------------

source("baseline_model.R")
source("baseline_eng_model.R")
source("tree_model.R")
source("tree_eng_model.R")
source("rf_model.R")
source("rf_eng_model.R")
source("xgb_model.R")
source("xgb_eng_model.R")
source("xgb_tuned_model.R")
source("xgb_tuned_eng_model.R")
source("svm_model.R")
source ("svm_eng_model.R")
source("cluster_model.R")


# Results Comparison ----------------------------
runs <- c(list(Original = baseline_run, Engineered = eng_run,
             OriginalTree = tree_run, EngineeredTree  = tree_eng_run,
             OriginalRF = rf_run, EngineeredRF = rf_eng_run,
             OriginalXGB = xgb_run, EngineeredXGB = xgb_eng_run,
             OriginalXGBTuned = xgb_tuned_run,
             EngineeredXGBTuned = xgb_tuned_eng_run,
             OriginalSVM = svm_run,
             EngineeredSVM = svm_eng_run),
          cluster_runs)
print(results_table(runs))
fwrite(results_table(runs), file.path(dir.plots, "results_table.csv"))

delong_test(runs$Original, runs$Engineered)
delong_test(runs$OriginalTree, runs$EngineeredTree)
delong_test(runs$OriginalRF, runs$EngineeredRF)
delong_test(runs$OriginalXGB, runs$EngineeredXGB)
delong_test(runs$OriginalXGB, runs$OriginalXGBTuned)
delong_test(runs$EngineeredXGB, runs$EngineeredXGBTuned)
delong_test(runs$Engineered, runs$EngineeredCluster)
delong_test(runs$OriginalSVM, runs$EngineeredSVM)

save_plot(plot_roc(runs, "Test ROC curves"))
save_plot(plot_cm(runs, "Confusion matrices (test, F1-optimal threshold per model)"))
save_plot(plot_prob_dist(runs, "Predicted probability distributions (test)"))

# Profit Evaluation -----------------------------
profit_runs <- runs[c("Original", "Engineered", "OriginalTree", "EngineeredTree",
                      "OriginalRF", "EngineeredRF", "OriginalXGB", "EngineeredXGB","OriginalSVM","EngineeredSVM")]
print(profit_table(profit_runs, par.ratios))
#fwrite(profit_table(profit_runs, par.ratios), file.path(dir.plots, "profit_table.csv"))
save_plot(plot_profit(profit_runs[grep("^Engineered", names(profit_runs))],
                      par.ratios, "Profit by threshold (test, engineered features)"))

