# Monthly Academic & Government Monitor --------------------------------------
# Open Monitor.Rproj, edit the month below, then click Source in RStudio.

report_month <- "2026-11"   # YYYY-MM or "latest" for the last closed month
months_to_export <- NULL    # NULL keeps all history. Use 12, 24, etc. to shorten it.
refresh <- FALSE            # TRUE refreshes the regular data and its history.
run_forward_budgets <- FALSE # TRUE checks annual budgets. FALSE reuses saved figures.

# Setup --------------------------------------------------------------------
if (getRversion() < "4.2.3") {
  stop("Please use R 4.2.3 or newer.")
}
if (!file.exists("R/sources.R")) {
  stop("Open Monitor.Rproj before sourcing run_monitor.R.")
}

# Build the workbook -------------------------------------------------------
# The seven data frames remain available as 'monitor' in the Environment pane.
monitor <- local({
  source("R/sources.R", local = TRUE, encoding = "UTF-8")
  source("R/europe.R", local = TRUE, encoding = "UTF-8")
  source("R/excel.R", local = TRUE, encoding = "UTF-8")

  end <- resolve_month(report_month)
  check_excel_months(months_to_export)
  stopif(
    !isTRUE(run_forward_budgets) && !isFALSE(run_forward_budgets),
    "Set run_forward_budgets to TRUE or FALSE."
  )
  records <- get_records(end, refresh)
  records$forward <- forward_budgets(end, run_forward_budgets)
  tables <- build_tables(records)
  tables <- excel_window(tables, end, records$europe$cut, months_to_export)
  save_excel(tables, "output/Current/Monitor_Data.xlsx")
  tables
})
