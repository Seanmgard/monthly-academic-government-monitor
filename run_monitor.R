# Rebuild the November 2026 example offline. This keeps live output untouched.
source("R/load.R", encoding = "UTF-8")
result <- run_monitor("replay", snapshot = "snapshot/2026-11", output = "example")
print(result$workbook)

