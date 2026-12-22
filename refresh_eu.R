# Optional independent EU-only run. For the entire monitor, use refresh_month.R instead.
# Optionally choose a completed month in YYYY-MM format. NULL targets last month.
issue_month <- NULL
source("R/load.R", encoding = "UTF-8")
result <- run_eu("refresh", end = issue_month)
print(result$directory)
print(result$snapshot)
# After reviewing the tables, rerender this exact release without network calls:
# run_eu("replay", snapshot = result$snapshot, reviewed = TRUE)

