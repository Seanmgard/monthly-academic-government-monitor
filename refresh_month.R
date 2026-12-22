# Open Monitor.Rproj and Source this file once each month. No edits are required.
issue_month  <- NULL   # Last closed month. Set "YYYY-MM" to choose another.
excel_months <- NULL   # All available months. Set 12L for a smaller workbook.
data_only    <- FALSE  # TRUE skips the note and the separate Europe publications.
full_history <- FALSE  # TRUE rechecks every US month against the source.

source("R/load.R", encoding = "UTF-8")
result <- run_monitor("refresh", end = issue_month, excel_months = excel_months,
                      data_only = data_only, fresh_cache = full_history)
print(result$workbook)

