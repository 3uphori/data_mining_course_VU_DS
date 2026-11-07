  # Library Loading -------------------------------
library(data.table)  # data manipulation
library(ggplot2)     # plotting
library(scales)      # axis / label formatting
library(patchwork)   # combining multiple plots
library(GGally)      # pairwise plots
library(corrplot)    # correlation matrices

# Global Parameter Declaration ------------------
par.yyyy <- 2025
par.boot <- 1000
par.cores <- 4
par.cor <- 0.4  # |r| above which a correlation counts as high
par.vif <- 5    # VIF above which multicollinearity counts as high
par.rare <- 0.01  # share of sessions below which a category level is binned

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

# Model Building --------------------------------
source("baseline_model.R")
source("baseline_eng_model.R")

# Results Comparison ----------------------------
runs <- list(Original = baseline_run, Engineered = eng_run)
print(results_table(runs))
delong_test(runs$Original, runs$Engineered)
save_plot(plot_roc(runs, "Logistic regression, test ROC curves"))
save_plot(plot_cm(runs, "Confusion matrices (test, threshold = 0.5)"))


