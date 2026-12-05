# Inspecting Data ---------------------------------
print(dim(dt))
print(head(dt))
print(summary(dt))

# Depicting Column Types ----------------------------
print(sapply(dt, class))

# Handling Whitespace -------------------------------
chr_cols <- names(dt)[sapply(dt, is.character)]
dt[, (chr_cols) := lapply(.SD, function(x) trimws(gsub("\\s+", " ", x))),
     .SDcols = chr_cols]
setnames(dt, trimws(names(dt)))

# Handling Duplicates -------------------------------
# No session ID exists, so duplicates may also be distinct identical sessions
cat("Duplicated rows:", sum(duplicated(dt)), "\n")
print(dt[duplicated(dt)])

# Checking Missing Observations ---------------------
print(colSums(is.na(dt)))

# Converting Variable Types -------------------------
# Month uses "June" while all other months are abbreviated
dt[Month == "June", Month := "Jun"]
dt[, Month := droplevels(factor(Month, levels = month.abb))]

fct_cols <- c("OperatingSystems", "Browser", "Region", "TrafficType", "VisitorType")
dt[, (fct_cols) := lapply(.SD, as.factor), .SDcols = fct_cols]

# Saving Cleaned Dataset --------------------------
save(dt, file = file.path(dir.cleaned.dt))
rm(chr_cols, fct_cols)
