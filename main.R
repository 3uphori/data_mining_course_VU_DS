# Library Loading -------------------------------
library(data.table)  # data manipulation
library(ggplot2)     # plotting
library(scales)      # axis / label formatting
library(patchwork)   # combining multiple plots
library(GGally)      # pairwise plots
library(corrplot)    # correlation matrices
library(ranger)      # tree models
library(xgboost)     # gradient boosting

# Global Parameter Declaration ------------------
par.yyyy <- 2025   # year used for seeding
par.boot <- 1000   # boot samples
par.cores <- 4     # cores used for parallel computing
par.trees <- 1000  # trees per random forest
par.cor <- 0.4     # |r| above which a correlation counts as high
par.vif <- 5       # VIF above which multicollinearity counts as high
par.rare <- 0.01   # share of sessions below which a category level is binned
par.xgb.rounds <- 200  # boosting rounds for XGBoost
par.k <- 5        # number of session clusters (based on literature review)
par.ratios <- c(2, 5, 10, 20, 50)  # cost:gain ratios for the profit evaluation

# Colour palettes used by all charts, edit the hex codes to restyle them
par.col.cat <- c(
  "#2a78d6",  # 1 blue    (Revenue = TRUE)
  "#eb6834",  # 2 orange  (Revenue = FALSE)
  "#1baf7a",  # 3 aqua
  "#eda100",  # 4 yellow
  "#e87ba4",  # 5 magenta
  "#008300"   # 6 green
)
par.col.grad <- c(
  low  = "#2a78d6",  # most negative value
  mid  = "#f0efec",  # zero
  high = "#e34948"   # most positive value
)

dir.dt <- "online_shoppers_intention.csv"
dir.cleaned.dt <- "data_cleaned.RData"
dir.plots <- "graphs"
dir.create(dir.plots, showWarnings = FALSE)

# Custom Function Declaration -------------------
source("functions.R")

# Dataset sourcing ------------------------------
original_data_copy <- fread(dir.dt)
dt <- copy(original_data_copy)

# Data Cleaning ---------------------------------
source("data_cleaning.R")

# Feature Engineering --------------------------
source("feature_engineering.R")

# Exploratory Data Analysis ---------------------
source("eda.R")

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
source("cluster_model.R")

# Results Comparison ----------------------------
runs <- list(Original = baseline_run, Engineered = eng_run,
             OriginalTree = tree_run, EngineeredTree  = tree_eng_run,
             OriginalRF = rf_run, EngineeredRF = rf_eng_run,
             OriginalXGB = xgb_run, EngineeredXGB = xgb_eng_run,
             OriginalXGBTuned = xgb_tuned_run,
             EngineeredXGBTuned = xgb_tuned_eng_run)
runs <- c(runs, cluster_runs)
print(results_table(runs))
delong_test(runs$Original, runs$Engineered)
delong_test(runs$OriginalTree, runs$EngineeredTree)
delong_test(runs$OriginalRF, runs$EngineeredRF)
delong_test(runs$OriginalXGB, runs$EngineeredXGB)
delong_test(runs$OriginalXGB, runs$OriginalXGBTuned)
delong_test(runs$EngineeredXGB, runs$EngineeredXGBTuned)
delong_test(runs$Engineered, runs$EngineeredCluster)
delong_test(runs$EngineeredTree, runs$`Tree EngineeredCluster`)
delong_test(runs$EngineeredRF, runs$`RF EngineeredCluster`)
delong_test(runs$EngineeredXGB, runs$`XGB EngineeredCluster`)
save_plot(plot_roc(runs, "Test ROC curves"))
save_plot(plot_cm(runs, "Confusion matrices (test, F1-optimal threshold per model)"))
save_plot(plot_prob_dist(runs, "Predicted probability distributions (test)"))

# Profit Evaluation -----------------------------
profit_runs <- runs[c("Original", "Engineered", "OriginalTree", "EngineeredTree",
                      "OriginalRF", "EngineeredRF", "OriginalXGB", "EngineeredXGB")]
print(profit_table(profit_runs, par.ratios))
save_plot(plot_profit(profit_runs[grep("^Engineered", names(profit_runs))],
                      par.ratios, "Profit by threshold (test, engineered features)"))

