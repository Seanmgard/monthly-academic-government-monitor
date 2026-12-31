# Monthly Academic & Government Monitor --------------------------------------
# Open Monitor.Rproj, edit the month below, then click Source in RStudio.
# If you use httr::set_config(proxy_config), run that first in the same R session.

report_month <- "2026-11"   # YYYY-MM or "latest" for the last closed month
months_to_export <- NULL    # NULL keeps all history. Use 12, 24, etc. to shorten it.
refresh <- FALSE            # TRUE refreshes the regular data and its history.
run_forward_budgets <- FALSE # TRUE checks annual budgets. FALSE reuses saved figures.
use_work_proxy <- FALSE     # TRUE prompts only if no httr proxy is configured.
check_treasury_only <- FALSE # TRUE tests one live Treasury query without writing any files.

# Setup --------------------------------------------------------------------
if (getRversion() < "4.2.3") {
  stop("Please use R 4.2.3 or newer.")
}
if (!file.exists("R/sources.R")) {
  stop("Open Monitor.Rproj before sourcing run_monitor.R.")
}

# Build the workbook -------------------------------------------------------
# The workbook run returns seven tables. A connection check returns only Treasury.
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
  for (setting in list(use_work_proxy, check_treasury_only)) {
    stopif(
      !isTRUE(setting) && !isFALSE(setting),
      "Set use_work_proxy and check_treasury_only to TRUE or FALSE."
    )
  }
  if (use_work_proxy && !session_proxy()) {
    monitor_proxy <- work_proxy()
  }
  if (check_treasury_only) {
    months <- months_to(end, 38L)
    network <- if (session_proxy()) {
      "existing httr proxy"
    } else if (use_work_proxy) {
      "RStudio proxy prompt"
    } else {
      "session network defaults"
    }
    message("Testing the live Treasury API using ", network, ".")
    outlays <- pull_mts(months, as.character(Sys.Date()), check_only = TRUE)
    message(
      "Treasury check passed. Received ", nrow(outlays), " months from ", min(months),
      " through ", end, ". Set check_treasury_only to FALSE for the workbook."
    )
    list(Treasury = outlays)
  } else {
    records <- get_records(end, refresh)
    records$forward <- forward_budgets(end, run_forward_budgets)
    tables <- build_tables(records)
    tables <- excel_window(tables, end, records$europe$cut, months_to_export)
    save_excel(tables, "output/Current/Monitor_Data.xlsx")
    tables
  }
})
