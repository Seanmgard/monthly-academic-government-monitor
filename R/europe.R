# European funding collection ----------------------------------------------

# The two Excel sheets combine four grant feeds and the EU27 funding series.
# Grants use a two-month reporting lag. Budgets retain each publisher's calendar.
collect_europe <- function(end, asof) {
  states <- states_pull(asof)
  grants <- pull_europe(end, asof)
  health <- health_pull(end, asof)
  states$agencies <- agency_pull(end, asof)
  list(grants = grants, health = health, states = states)
}

# The fixed programme definitions also serve as the source guide.
programme_dictionary <- function(inputs = "inputs") {
  definitions <- input_sheet("National programmes", inputs) |>
    mutate(primary = as.logical(primary))
  stopif(anyNA(definitions$primary), "Use TRUE or FALSE for primary in National programmes.")
  check_unique(definitions, "series")
  check_unique(filter(definitions, primary), "country")
  stopif(
    !setequal(definitions$country[definitions$primary], names(eu27)),
    "Review national coverage."
  )
  definitions
}

# Country totals for the EU funding table ----------------------------------

cohesion_totals <- function(cells, end) {
  # Use only complete reporting cycles. An individual cycle is cumulative.
  totals <- cells |>
    filter(period <= end) |>
    group_by(period) |>
    filter(n_distinct(country) == length(eu27)) |>
    group_by(period, country) |>
    summarise(
      plan = sum(plan),
      eu_plan = sum(eu_plan),
      fixed_selected = if (any(field == "004")) sum(selected[field == "004"]) else NA_real_,
      fixed_declared = if (any(field == "004")) sum(declared[field == "004"]) else NA_real_,
      selected = sum(selected),
      declared = sum(declared),
      older = sum(carried),
      under_review = sum(review),
      .groups = "drop"
    )
  stopif(n_distinct(totals$period) < 2L, "No two complete cohesion reporting cycles.")
  totals
}

national_totals <- function(s, dictionary) {
  x <- s$states$agencies$data
  w <- s$europe$months
  current_year <- ag_year(s$end)
  rolled <- dictionary$series[dictionary$frequency == "Rolling year"]
  # Group monthly commitments into four full years using the same cut as CORDIS.
  windows <- tibble(month = w, year_ended = rep(w[seq(12, 48, 12)], each = 12))
  other <- x |>
    left_join(windows, by = c("period" = "month"), relationship = "many-to-one") |>
    mutate(period = if_else(series %in% rolled, year_ended, period)) |>
    filter(!is.na(period)) |>
    group_by(country, series, period, currency) |>
    summarise(
      records = n(),
      reported = sum(is.finite(amount)),
      value = if (reported > 0) sum(amount, na.rm = TRUE) else NA_real_,
      quarters = if (first(series) == "CY_RIF") {
        n_distinct((as.integer(substr(event, 6, 7)) - 1) %/% 3)
      } else {
        NA_integer_
      },
      .groups = "drop"
    )
  domestic <- bind_rows(
    s$health$de_grants |>
      filter(reason == "In scope") |>
      transmute(country = "DE", series = "DE_FK", month, eur),
    s$health$fr_grants |>
      filter(reason == "In scope") |>
      transmute(country = "FR", series = "FR_ANR", month, eur)
  ) |>
    inner_join(windows, by = "month", relationship = "many-to-one") |>
    group_by(country, series, period = year_ended) |>
    summarise(currency = "EUR", records = n(), reported = n(), value = sum(eur), .groups = "drop")

  totals <- bind_rows(other, domestic) |>
    mutate(
      yr = as.integer(substr(period, 1, 4)),
      comment = case_when(
        is.na(value) ~ "No reported value",
        yr > current_year ~ "Later year",
        series == "CY_RIF" & quarters != 4 ~ "Index does not cover all quarters",
        series == "IE_RI" & yr < 2025 ~ "Inaugural partial year",
        series %in%
          c("NL_NWO", "PL_NCN", "PT_FCT", "IE_RI", "CY_RIF") &
          yr >= current_year ~ "Open calendar year",
        TRUE ~ ""
      ),
      eligible = comment == ""
    )
  check_unique(totals, c("series", "period"))
  totals
}

# UKRI and CORDIS grant records --------------------------------------------

# European commitments. Never mix currencies or treat UK lead values as local receipts.
gtr_base <- "https://gtr.ukri.org/api/v3"
gtr_categories <- c("Research Grant", "Research and Innovation")
gtr_pages <- function(year, asof) {
  page_get <- function(i) {
    x <- decode(
      fetch(
        paste("gtr/v3", asof, "research2", year, i, sep = "/"),
        paste0(gtr_base, "/awards"),
        list(year = year, category = gtr_categories, .multi = "explode", size = 100L, page = i),
        spacing = .55
      ),
      FALSE
    )
    p <- x$paging
    stopif(
      is.null(p) ||
        p$page != i ||
        p$size != 100L ||
        p$totalPages != ceiling(p$totalSize / 100) ||
        length(x$awardList) != min(100, p$totalSize - (i - 1) * 100),
      "UKRI paging error for ",
      year
    )
    x
  }
  first <- page_get(1L)
  n <- first$paging$totalSize
  stopif(n < 1, "No UKRI data for ", year)
  message(year, " • ", n, " research grants")
  pages <- map(seq_len(first$paging$totalPages), function(i) if (i == 1) first else page_get(i))
  stamp <- unique(map_chr(pages, ~ scalar(.x$common$lastDataRefreshDate)))
  stopif(
    length(stamp) != 1 || anyNA(stamp) || any(map_int(pages, ~ .x$paging$totalSize) != n),
    "Inconsistent UKRI releases"
  )
  fields <- c(
    "id",
    "fundingOrgName",
    "grantCategory",
    "grantRefNumber",
    "financeAwardId",
    "leadOrgId",
    "leadOrgName",
    "startDate",
    "endDate",
    "projectStatus",
    "totalGrantValue",
    "uiPath"
  )
  rows <- unlist(lapply(pages, function(x) x$awardList), recursive = FALSE)
  a <- as_tibble(setNames(
    lapply(fields, function(k) {
      vapply(rows, function(x) as.character(scalar(x$awardListItem[[k]])), character(1))
    }),
    fields
  )) |>
    mutate(
      totalGrantValue = as.numeric(totalGrantValue),
      startDate = substr(startDate, 1, 10),
      endDate = substr(endDate, 1, 10),
      data_release = stamp
    )
  check_unique(a, "id")
  stopif(
    nrow(a) != n ||
      anyNA(a[c("leadOrgId", "startDate", "fundingOrgName", "grantCategory")]) ||
      any(!a$grantCategory %in% gtr_categories | substr(a$startDate, 1, 4) != as.character(year)),
    "UKRI query mismatch"
  )
  a
}

gtr_org <- function(id, asof) {
  stopif(!grepl("^[0-9a-fA-F-]{36}$", id), "Unexpected UKRI organisation ID")
  x <- decode(
    fetch(
      paste("gtr/v3", asof, "organisations", id, sep = "/"),
      paste0(gtr_base, "/organisations/", id),
      spacing = .55
    ),
    FALSE
  )
  stopif(!identical(x$organisationListItem$id, id), "UKRI organisation ID mismatch")
  tibble(
    leadOrgId = id,
    org_name = scalar(x$organisationListItem$name),
    type = scalar(x$type),
    country = scalar(x$country),
    org_release = scalar(x$common$lastDataRefreshDate)
  )
}

gtr_pull <- function(years, asof) {
  a <- map_dfr(years, ~ gtr_pages(.x, asof))
  check_unique(a, "id")
  a <- a |> mutate(code = sub("/.*", "", sub("^UKRI/", "", financeAwardId)))
  b <- a |> filter(code %in% c("MR", "BB"))
  ids <- sort(unique(b$leadOrgId))
  message(length(ids), " lead organisations")
  o <- map_dfr(ids, ~ gtr_org(.x, asof))
  check_unique(o, "leadOrgId")
  audit <- a |>
    group_by(year = substr(startDate, 1, 4), grantCategory, fundingOrgName, code, data_release) |>
    summarise(records = n(), .groups = "drop")
  list(rows = left_join(b, o, by = "leadOrgId", relationship = "many-to-one"), audit = audit)
}

cordis_url <- "https://cordis.europa.eu/data/cordis-HORIZONprojects-csv.zip"
eu27 <- c(
  AT = "Austria",
  BE = "Belgium",
  BG = "Bulgaria",
  HR = "Croatia",
  CY = "Cyprus",
  CZ = "Czechia",
  DK = "Denmark",
  EE = "Estonia",
  FI = "Finland",
  FR = "France",
  DE = "Germany",
  EL = "Greece",
  HU = "Hungary",
  IE = "Ireland",
  IT = "Italy",
  LV = "Latvia",
  LT = "Lithuania",
  LU = "Luxembourg",
  MT = "Malta",
  NL = "Netherlands",
  PL = "Poland",
  PT = "Portugal",
  RO = "Romania",
  SK = "Slovakia",
  SI = "Slovenia",
  ES = "Spain",
  SE = "Sweden"
)
europe_end <- function(report) shift(report, -2L)
# Free text in the bulk CSV is not uniformly escaped. Use the exporter’s exact quoted field
# boundaries and reject a changed schema, invalid line width or ambiguous record boundary.
cordis_fields <- function(path, fields, record_start = '^"[0-9]+";"') {
  dat <- readLines(path, warn = FALSE, encoding = "UTF-8")
  dat[1] <- sub("^\ufeff", "", dat[1])
  h <- strsplit(substr(dat[1], 2, nchar(dat[1]) - 1), '";"', fixed = TRUE)[[1]]
  rows <- dat[-1]
  idx <- which(grepl(record_start, rows, perl = TRUE))
  stopif(
    !length(idx) || idx[1] != 1L || anyDuplicated(h) > 0 || !all(fields %in% h),
    "Unexpected CORDIS schema in ",
    basename(path)
  )
  if (length(idx) < length(rows)) {
    ends <- c(idx[-1] - 1L, length(rows))
    for (k in which(idx < ends)) {
      rows[idx[k]] <- paste(rows[idx[k]:ends[k]], collapse = " ")
    }
    rows <- rows[idx]
  }
  stopif(any(!endsWith(rows, '"')), "Unterminated field in ", basename(path))
  # Keep terminal empty fields by retaining the final quote until after splitting.
  pieces <- strsplit(sub('^"', "", rows), '";"', fixed = TRUE)
  stopif(any(lengths(pieces) != length(h)), "Unexpected field count in ", basename(path))
  q <- matrix(
    unlist(pieces, use.names = FALSE),
    ncol = length(h),
    byrow = TRUE,
    dimnames = list(NULL, h)
  )
  q[, length(h)] <- sub('"$', "", q[, length(h)])
  as_tibble(q[, fields, drop = FALSE])
}

cordis_pull <- function(asof) {
  bytes <- fetch(paste0("cordis/", asof, "/horizon"), cordis_url)
  f <- tempfile(fileext = ".zip")
  tmp <- mkdir(tempfile())
  on.exit(unlink(c(f, tmp), recursive = TRUE), add = TRUE)
  writeBin(bytes, f)
  files <- c("project.csv", "organization.csv", "legalBasis.csv")
  info <- utils::unzip(f, list = TRUE)
  stopif(any(table(factor(info$Name, levels = files)) != 1L), "CORDIS tables missing or repeated")
  date <- min(substr(as.character(info$Date[info$Name %in% files]), 1, 10))
  utils::unzip(f, files = files, exdir = tmp)
  p <- cordis_fields(
    file.path(tmp, files[1]),
    c("id", "status", "ecSignatureDate", "frameworkProgramme", "ecMaxContribution")
  )
  h <- cordis_fields(file.path(tmp, files[3]), c("legalBasis", "projectID"), '^"[^"]+";"')
  o <- cordis_fields(
    file.path(tmp, files[2]),
    c(
      "projectID",
      "organisationID",
      "name",
      "activityType",
      "country",
      "role",
      "order",
      "ecContribution",
      "netEcContribution",
      "endOfParticipation"
    )
  )
  check_unique(p, "id")
  stopif(
    any(!o$projectID %in% p$id) ||
      any(!h$projectID %in% p$id) ||
      any(p$frameworkProgramme != "HORIZON") ||
      !all(names(eu27) %in% o$country) ||
      "GR" %in% o$country,
    "Check CORDIS participant or country keys"
  )
  euros <- function(z) {
    n <- suppressWarnings(as.numeric(sub(",", ".", z, fixed = TRUE)))
    stopif(
      any(z != "" & !is.finite(n)) || any(n < 0, na.rm = TRUE),
      "Unrecognized or negative CORDIS amount"
    )
    n
  }
  p$ecMaxContribution <- euros(p$ecMaxContribution)
  o$netEcContribution <- euros(o$netEcContribution)
  o$ecContribution <- euros(o$ecContribution)
  stopif(
    any(is.na(o$netEcContribution) & coalesce(o$ecContribution, 0) > 0),
    "Missing net allocation for a funded CORDIS participant"
  )
  # Mark each project once. A project can have several Health codes and many different participants.
  health_ids <- unique(h$projectID[grepl("^HORIZON[.]2[.]1([.]|$)", h$legalBasis)])
  stopif(!length(health_ids), "CORDIS Health programme key missing")
  a <- o |>
    filter(country %in% names(eu27), activityType %in% c("HES", "REC"), netEcContribution > 0) |>
    left_join(
      p |>
        transmute(
          projectID = id,
          project_status = status,
          ecSignatureDate,
          health = id %in% health_ids
        ),
      by = "projectID",
      relationship = "many-to-one"
    ) |>
    mutate(month = na_if(ym(ecSignatureDate), ""), name = str_squish(name)) |>
    select(
      month,
      ecSignatureDate,
      projectID,
      organisationID,
      order,
      name,
      country,
      activityType,
      role,
      netEcContribution,
      health,
      project_status,
      endOfParticipation
    )
  check_unique(a, c("projectID", "organisationID", "order"))
  stopif(
    any(!is.na(a$month) & is.na(as.Date(a$ecSignatureDate, format = "%Y-%m-%d"))),
    "Unrecognized signature date"
  )
  audit <- tibble(
    archive_date = date,
    sha256 = sha(f),
    project_rows = nrow(p),
    participant_rows = nrow(o),
    legal_rows = nrow(h),
    latest_signature = max(p$ecSignatureDate),
    health_ids = length(health_ids),
    net_all_participants = sum(o$netEcContribution, na.rm = TRUE),
    max_all_projects = sum(p$ecMaxContribution, na.rm = TRUE),
    undated_projects = sum(!nzchar(p$ecSignatureDate)),
    undated_eu_hes_rows = sum(is.na(a$month) & a$activityType == "HES"),
    undated_eu_hes_eur = sum(a$netEcContribution[is.na(a$month) & a$activityType == "HES"]),
    missing_net_rows = sum(is.na(o$netEcContribution)),
    undated_eu_rec_rows = sum(is.na(a$month) & a$activityType == "REC"),
    undated_eu_rec_eur = sum(a$netEcContribution[is.na(a$month) & a$activityType == "REC"])
  )
  list(rows = a, audit = audit)
}

# The complete panel is refreshed on each new as-of date. A two-calendar-month
# lag keeps the publication cut stable despite uneven reporting calendars.
europe_join <- function(report, asof, cordis, gtr) {
  cut <- europe_end(report)
  months <- months_to(cut, 48)
  eu <- cordis$rows
  uk <- gtr$rows
  release <- unique(c(gtr$audit$data_release, uk$data_release, uk$org_release))
  stopif(
    anyNA(release) || length(release) != 1L,
    "UKRI data release changed during retrieval. Re-fetch under a new cache."
  )
  stamps <- as.Date(c(cordis$audit$archive_date, release))
  stopif(
    anyNA(stamps) ||
      any(stamps <= last_day(cut) | stamps > as.Date(asof) | stamps < as.Date(asof) - 63) ||
      ym(cordis$audit$latest_signature) <= cut ||
      max(ym(uk$startDate)) < cut,
    "Incomplete European coverage. Check the dates of both releases before trying again."
  )
  check_unique(uk, "id")
  check_unique(uk, "financeAwardId")
  stopif(
    any(!grepl("^(UKRI/)?(MR|BB)/[^/]+/[0-9]+$", uk$financeAwardId)),
    "Review UKRI finance ID format before continuing"
  )
  stopif(
    any(!uk$grantCategory %in% gtr_categories) ||
      !all(uk$code %in% c("MR", "BB")) ||
      !all(unique(substr(months, 1, 4)) %in% gtr$audit$year) ||
      sum(gtr$audit$records[gtr$audit$code %in% c("MR", "BB")]) != nrow(uk),
    "Review the UKRI category and code reconciliation"
  )
  # '/1' is a deliberately limited original-reference screen. Never infer a missing funder.
  uk <- uk |>
    mutate(
      month = ym(startDate),
      funder_unavailable = fundingOrgName == "UKRI Funder Unavailable",
      reason = case_when(
        !month %in% months ~ "Outside analysis window",
        !endsWith(financeAwardId, "/1") ~ "Later reference suffix",
        is.na(country) | is.na(type) ~ "Missing organisation class or country",
        country != "United Kingdom" ~ "Non-UK lead",
        type != "Academic" ~ "Non-academic lead",
        is.na(totalGrantValue) | totalGrantValue <= 0 ~ "Value missing or nonpositive",
        TRUE ~ "In scope"
      ),
      url = paste0("https://gtr.ukri.org", uiPath)
    ) |>
    select(-uiPath)
  stopif(any(uk$reason == "Value missing or nonpositive"), "Incomplete original UK grant amount")
  eu <- eu |>
    mutate(
      reason = case_when(
        is.na(month) ~ "No EC signature date",
        !month %in% months ~ "Outside analysis window",
        TRUE ~ "In scope"
      )
    )
  list(
    cut = cut,
    months = months,
    eu = eu,
    uk = uk,
    cordis = cordis$audit,
    gtr = gtr$audit,
    releases = tibble(
      source = c("CORDIS", "UKRI"),
      release = as.character(stamps),
      release_basis = c(
        "Oldest of the three archive member dates",
        "lastDataRefreshDate on all pages"
      ),
      assembled = asof,
      report = report,
      cut = cut,
      lag_months = 2L,
      first_month = months[1]
    )
  )
}

pull_europe <- function(report, asof) {
  message("Refreshing Horizon Europe allocations and UKRI awards through ", europe_end(report))
  years <- as.integer(unique(substr(months_to(europe_end(report), 48L), 1, 4)))
  europe_join(report, asof, cordis_pull(asof), gtr_pull(years, asof))
}

# Eurostat and DG REGIO ----------------------------------------------------

# Pan-EU sources. One government funding observation belongs to one performer sector.
# Missing, suppressed and observed zero are distinct. Retain source flags in the long export.
stat_query <- c(
  rd_e_gerdfund = "rd_e_gerdfund?unit=MIO_EUR&sinceTimePeriod=2016&lang=en",
  rd_e_gerdsc = "rd_e_gerdsc?unit=MIO_EUR&sectperf=GOV&sectperf=HES&ford=FORD3&ford=FORD1&sinceTimePeriod=2016&lang=en",
  rd_e_gerdcost = "rd_e_gerdcost?lang=en&unit=MIO_EUR&sinceTimePeriod=2016",
  rd_e_gerdins = "rd_e_gerdins?lang=en&unit=MIO_EUR",
  gba_fundmod = "gba_fundmod?lang=en&unit=MIO_EUR&sinceTimePeriod=2016",
  gov_10a_exp = "gov_10a_exp?lang=en&unit=MIO_EUR&sector=S13&cofog99=GF0705&sinceTimePeriod=2016&na_item=TE&na_item=P51G&na_item=P2"
)
stat_root <- "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/"
coh_id <- "3git-md5z"
coh_root <- paste0("https://cohesiondata.ec.europa.eu/resource/", coh_id, ".csv")
coh_meta <- "https://cohesiondata.ec.europa.eu/api/views/3git-md5z.json"
coh_cost <- "total_eligiblecost_of_selectedoperations"
coh_spent <- "totalspendeligibleexpenditure_declared"
coh_where <- "category_code in ('004','008','012') AND fund in ('ERDF','JTF') AND dimension_type='Intervention Field'"
coh_select <- "ms,cci,programme_short_title,fund,category_region_name,tod_cycle,tod_reference_version,tod_status_short_name,priority_code,spec_obj_code,category_code,category_short_title,eu_amount,total_amount,total_eligiblecost_of_selectedoperations,totalspendeligibleexpenditure_declared,is_latest_tod_cycle"
coh_order <- "tod_cycle,ms,category_code,cci,priority_code,spec_obj_code,category_region_name,fund"
coh_group <- "tod_cycle,ms,category_code"
coh_control <- paste0(
  coh_group,
  ",count(*),sum(total_amount),sum(",
  coh_cost,
  "),sum(",
  coh_spent,
  ")"
)
coh_query <- function(audit = FALSE) {
  x <- if (audit) {
    list("$where" = coh_where, "$select" = coh_control, "$group" = coh_group, "$limit" = "10000")
  } else {
    list("$select" = coh_select, "$where" = coh_where, "$limit" = "10000", "$order" = coh_order)
  }
  paste0(
    coh_root,
    "?",
    paste0(names(x), "=", vapply(x, curl::curl_escape, character(1)), collapse = "&")
  )
}

state_bins <- list(
  rd_e_gerdfund = c("sectperf", "sectfund"),
  rd_e_gerdsc = c("ford", "sectperf"),
  rd_e_gerdcost = c("expend", "sectperf"),
  rd_e_gerdins = "sectperf",
  gba_fundmod = "fund",
  gov_10a_exp = c("sector", "cofog99", "na_item")
)
state_parse <- function(k, b, asof) {
  x <- decode(b, FALSE)
  axes <- unlist(x$id)
  size <- as.integer(unlist(x$size))
  stopif(
    !setequal(axes, c("freq", "unit", "time", "geo", state_bins[[k]])) ||
      length(size) != length(axes) ||
      !identical(x$source, "ESTAT") ||
      tolower(x$extension$id) != k ||
      substr(x$updated, 1, 10) > asof,
    "Check dimensions or release date for ",
    k
  )
  # Include status-only cells. Eurostat delivers sparse JSON-stat in row-major order.
  vals <- unlist(x$value, use.names = TRUE)
  st <- unlist(x$status, use.names = TRUE)
  ix <- union(names(vals), names(st))
  pos <- as.numeric(ix)
  stopif(
    !length(vals) ||
      anyDuplicated(names(vals)) > 0 ||
      length(pos) < length(vals) ||
      anyNA(pos) ||
      any(pos < 0 | pos >= prod(size)),
    "Expected sparse JSON-stat values in ",
    k
  )
  dimx <- setNames(vector("list", length(axes)), axes)
  for (j in rev(seq_along(axes))) {
    ind <- unlist(x$dimension[[axes[j]]]$category$index)
    stopif(
      length(ind) != size[j] || !setequal(as.integer(ind), seq_len(size[j]) - 1L),
      "Invalid index for ",
      k
    )
    dimx[[j]] <- names(ind)[match(pos %% size[j], ind)]
    pos <- pos %/% size[j]
  }
  flags <- if (length(st)) unname(st[ix]) else rep("", length(ix))
  d <- as_tibble(dimx) |>
    mutate(eur = round(as.numeric(vals[ix]) * 1e6, 2), flag = coalesce(as.character(flags), "")) |>
    filter(geo %in% names(eu27), as.integer(time) >= 2016L)
  stopif(
    !nrow(d) || any(d$unit != "MIO_EUR" | d$freq != "A"),
    "Check annual frequency and units in ",
    k
  )
  z <- switch(
    k,
    rd_e_gerdfund = d |>
      filter(
        sectperf %in% c("HES", "GOV"),
        sectfund %in% c("GOV", "TOTAL", "GOV_GUF", "GOV_DIR", "ROW_EC")
      ) |>
      mutate(sector = sectperf, detail = sectfund),
    rd_e_gerdsc = d |>
      filter(sectperf %in% c("HES", "GOV"), ford %in% c("FORD1", "FORD3")) |>
      mutate(sector = sectperf, detail = ford),
    rd_e_gerdcost = d |>
      filter(sectperf %in% c("HES", "GOV"), expend %in% c("CAP", "CAP_INSTRM")) |>
      mutate(sector = sectperf, detail = expend),
    rd_e_gerdins = d |>
      filter(sectperf %in% c("HEST_UNIHOS", "HEST_UNIRI", "GOV_CTL", "GOV_REG", "GOV_NPI")) |>
      mutate(sector = if_else(startsWith(sectperf, "GOV"), "GOV", "HES"), detail = sectperf),
    gba_fundmod = d |>
      filter(fund %in% c("INST", "PRJ", "TOTAL")) |>
      mutate(sector = "GBARD", detail = fund),
    gov_10a_exp = d |>
      filter(sector == "S13", cofog99 == "GF0705", na_item %in% c("TE", "P2", "P51G")) |>
      mutate(sector = "S13", detail = na_item)
  )
  z <- z |>
    transmute(
      dataset = k,
      country = geo,
      year = as.integer(time),
      sector,
      detail,
      eur,
      flag,
      updated = substr(x$updated, 1, 10)
    ) |>
    arrange(year, country, sector, detail)
  stopif(
    nrow(z) == 0L ||
      any(!is.finite(z$eur) & z$flag == "") ||
      any(z$eur < 0 & z$detail != "P51G", na.rm = TRUE),
    "Missing fields or unexpected sign in ",
    k
  )
  check_unique(z, c("country", "year", "sector", "detail"))
  z
}

coh_csv <- function(b) {
  x <- read_csv(
    b,
    col_types = cols(.default = "c"),
    na = "",
    trim_ws = TRUE,
    num_threads = 1,
    progress = FALSE,
    show_col_types = FALSE,
    name_repair = "check_unique"
  )
  stopif(
    nrow(problems(x)) > 0 || nrow(x) == 0 || nrow(x) >= 10000L,
    "Cohesion data truncated or schema changed. Review limits."
  )
  x
}

coh_compare <- function(cells, check) {
  keys <- c("period", "country", "field")
  built <- cells |>
    group_by(period, country, field) |>
    summarise(records = n(), across(c(plan, selected, declared), sum), .groups = "drop")
  check_unique(check, keys)
  full_join(built, check, by = keys, suffix = c("", "_api"), relationship = "one-to-one") |>
    mutate(
      match = coalesce(
        records == records_api &
          abs(plan - plan_api) < 0.015 &
          abs(selected - selected_api) < 0.015 &
          abs(declared - declared_api) < 0.015,
        FALSE
      )
    ) |>
    arrange(period, country, field)
}

coh_parse <- function(b, a, meta, asof) {
  v <- decode(meta, FALSE)
  upd <- format(
    as.POSIXct(v$rowsUpdatedAt, origin = "1970-01-01", tz = "UTC"),
    "%Y-%m-%d",
    tz = "UTC"
  )
  stopif(
    !identical(v$id, coh_id) || length(upd) != 1L || upd > asof,
    "Inconsistent cohesion release metadata"
  )
  cols <- strsplit(coh_select, ",", fixed = TRUE)[[1]]
  z <- coh_csv(b)
  require_cols(z, cols, coh_id)
  money <- function(x) num_strict(x, "Cohesion EUR")
  period_key <- function(x) paste0(substr(x, 1, 4), "-", substr(x, 5, 6))
  d <- z |>
    transmute(
      period = period_key(tod_cycle),
      country = ms,
      programme = cci,
      title = programme_short_title,
      fund,
      region = category_region_name,
      priority = priority_code,
      objective = spec_obj_code,
      field = category_code,
      activity = category_short_title,
      eu_plan = money(eu_amount),
      plan = money(total_amount),
      selected = money(total_eligiblecost_of_selectedoperations),
      declared = money(totalspendeligibleexpenditure_declared),
      version = tod_reference_version,
      status = tod_status_short_name,
      latest = is_latest_tod_cycle == "Y",
      carried = period_key(tod_reference_version) < period,
      review = status != "Sent"
    ) |>
    arrange(period, country, field, programme, priority, objective, region, fund)
  check_unique(
    d,
    c("period", "country", "programme", "fund", "region", "priority", "objective", "field")
  )
  stopif(
    anyNA(d) ||
      !setequal(d$country, names(eu27)) ||
      !all(d$fund %in% c("ERDF", "JTF")) ||
      !setequal(d$field, c("004", "008", "012")) ||
      any(!startsWith(d$activity, d$field)) ||
      any(!str_detect(d$period, "^[0-9]{4}-(0[1-9]|1[0-2])$")) ||
      any(d$period > ym(asof)) ||
      any(period_key(d$version) > d$period) ||
      any(d$latest != (d$period == max(d$period))) ||
      any(d$eu_plan < 0 | d$plan < 0) ||
      any(!str_detect(d$activity, regex("public research", ignore_case = TRUE))),
    "Review cohesion programme classification, date or missing amount"
  )
  control <- coh_csv(a) |>
    transmute(
      period = period_key(tod_cycle),
      country = ms,
      field = category_code,
      records = as.integer(count),
      plan = money(sum_total_amount),
      selected = money(sum_total_eligiblecost_of_selectedoperations),
      declared = money(sum_totalspendeligibleexpenditure_declared)
    ) |>
    arrange(period, country, field)
  stopif(
    !all(coh_compare(d, control)$match),
    "Cohesion fields do not tie to the independent publisher totals"
  )
  list(cohesion = d, control = control, updated = upd)
}

states_pull <- function(asof) {
  message("Checking all 27 member states against Eurostat and DG REGIO")
  read <- function(k, url) {
    fetch(
      paste0("states/", asof, "/", k, "_", substr(hsh_raw(charToRaw(url)), 1, 10)),
      url,
      spacing = .65
    )
  }
  inputs <- setNames(paste0(stat_root, stat_query), names(stat_query))
  urls <- c(inputs, cohesion = coh_query(), control = coh_query(TRUE), metadata = coh_meta)
  b <- imap(urls, ~ read(.y, .x))
  long <- map_dfr(names(inputs), ~ state_parse(.x, b[[.x]], asof))
  q <- coh_parse(b$cohesion, b$control, b$metadata, asof)
  log <- tibble(
    file = names(urls),
    url = unname(urls),
    checked = asof,
    sha256 = unname(map_chr(b, hsh_raw)),
    updated = c(
      map_chr(names(inputs), ~ unique(long$updated[long$dataset == .x])),
      rep(q$updated, 3)
    ),
    records = c(
      map_int(names(inputs), ~ sum(long$dataset == .x)),
      nrow(q$cohesion),
      nrow(q$control),
      1L
    )
  )
  list(
    long = long,
    cohesion = q$cohesion,
    control = q$control,
    files = log,
    asof = asof
  )
}

# Horizon Health | fixed institutional cohort -----------------------------

# Reproduce the input from the November 2026 snapshot for audit only. Never
# reselect institutions from a rolling window or a revised CORDIS download.
derive_eu_cohort <- function(eu) {
  baseline <- months_to("2024-09", 24L)
  eu |>
    filter(reason == "In scope", health, month %in% baseline, netEcContribution > 0) |>
    summarise(
      country = first(country),
      institution = first(name),
      activityType = first(activityType),
      eur_to_sep_2023 = round(sum(netEcContribution[month <= "2023-09"]), 2),
      eur_to_sep_2024 = round(sum(netEcContribution[month > "2023-09"]), 2),
      .by = organisationID
    ) |>
    filter(eur_to_sep_2023 > 0, eur_to_sep_2024 > 0) |>
    relocate(country) |>
    arrange(country, organisationID)
}

eu_cohort <- function(inputs = "inputs") {
  z <- input_sheet("EU27 institutions", inputs) |>
    mutate(across(c(eur_to_sep_2023, eur_to_sep_2024), as.numeric))
  require_cols(z, c("country", "organisationID", "institution", "activityType"))
  check_unique(z, "organisationID")
  # Allow sorting and display name edits without changing the denominator.
  members <- paste(sort(z$organisationID, method = "radix"), collapse = ",")
  frozen <- "6f45f34a315a6423bc72e46ec7e11e2218db0238e9bd001dd94b80f616b404b3"
  stopif(
    nrow(z) != 347L ||
      n_distinct(z$country) != 25L ||
      digest::digest(members, algo = "sha256", serialize = FALSE) != frozen ||
      any(!z$country %in% names(eu27)) ||
      any(!str_detect(z$organisationID, "^[0-9]{9}$")) ||
      any(!z$activityType %in% c("REC", "HES")) ||
      any(!nzchar(z$institution)) ||
      any(!is.finite(z$eur_to_sep_2023) | z$eur_to_sep_2023 <= 0) ||
      any(!is.finite(z$eur_to_sep_2024) | z$eur_to_sep_2024 <= 0),
    "Review the EU27 institutions tab. Expected 347 recurring Horizon Health recipients."
  )
  z
}

# Germany and France -------------------------------------------------------

# Public domestic health-research series. Currency in raw fact tables is EUR.
# No income, operating grant, investment, award or appropriation is added across feeds.
de_table_url <- "https://www.datenportal.bmftr.bund.de/portal/de/Tabelle-1.2.2.csv"
de_site <- "https://www.datenportal.bmftr.bund.de/portal/de/Tabelle-1.2.2.html"
foe_site <- "https://foerderportal.bund.de/foekat/jsp/StartAction.do?actionMode=list"
foe_url <- "https://foerderportal.bund.de/foekat/jsp/SucheAction.do"
plf_root <- "https://data.economie.gouv.fr/api/explore/v2.1/catalog/datasets"
anr_url <- "https://www.data.gouv.fr/api/1/datasets/60ca2086030c7b7e52e2c02e/"
anr_site <- "https://www.data.gouv.fr/datasets/anr-01-projets-anr-dos-et-dgds-detail-des-projets-et-des-partenaires"
fr_registry_url <- paste0(
  "https://data.enseignementsup-recherche.gouv.fr/api/explore/v2.1/catalog/datasets/",
  "fr-esr-structures-recherche-publiques-actives/exports/csv?select=numero_national_de_structure,libelle,",
  "sigles_des_tutelles,uai_des_tutelles,siret_des_tutelles,annee_de_creation,code_de_niveau_de_structure,",
  "code_domaine_scientifique,domaine_scientifique"
)
gb_url <- "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/gba_nabsfin07"
gb_query <- list(
  lang = "en",
  unit = "MIO_EUR",
  nabs07 = c("NABS07", "NABS123", "NABS133", "TOTAL"),
  .multi = "explode",
  sinceTimePeriod = "2016"
)
# Matching the recipient (not the implementing department) prevents accidental attribution to an affiliate.
de_entities <- tibble(
  id = c("DKFZ", "HMGU", "MDC", "HZI", "DZNE", "BIH", "CHAR"),
  label = c(
    "DKFZ",
    "Helmholtz Munich",
    "Max Delbrück Center",
    "HZI",
    "DZNE",
    "Berlin Institute of Health",
    "Charité"
  ),
  focus = c(
    "Cancer",
    "Health and environment",
    "Molecular medicine",
    "Infection research",
    "Neurodegeneration",
    "Translational medicine",
    "University medicine"
  ),
  recipient = c(
    "Deutsches Krebsforschungszentrum (DKFZ)",
    "Helmholtz Zentrum München Deutsches Forschungszentrum für Gesundheit und Umwelt (GmbH)",
    "Max-Delbrück-Centrum für Molekulare Medizin in der Helmholtz-Gemeinschaft (MDC)",
    "Helmholtz-Zentrum für Infektionsforschung GmbH",
    "Deutsches Zentrum für Neurodegenerative Erkrankungen e.V. (DZNE) in der Helmholtz-Gemeinschaft",
    NA_character_,
    "Charité - Universitätsmedizin Berlin"
  ),
  city = c("Heidelberg", "Oberschleißheim", "Berlin", "Braunschweig", "Bonn", "Berlin", "Berlin")
)
five_ids <- de_entities$id[1:5]
hsh_raw <- function(raw) digest::digest(raw, algo = "sha256", serialize = FALSE)
num_strict <- function(x, desc) {
  val <- suppressWarnings(as.numeric(x))
  stopif(any(!is.finite(val) & !is.na(x) & nzchar(x)), desc, " contains a non-numeric field")
  val
}

strict_csv <- function(b, keep = NULL, heads = TRUE) {
  p <- if (is.null(keep)) {
    cols(.default = "c")
  } else {
    do.call(cols_only, setNames(rep(list(col_character()), length(keep)), keep))
  }
  x <- read_delim(
    b,
    delim = ";",
    col_types = p,
    na = "",
    trim_ws = TRUE,
    col_names = heads,
    num_threads = 1,
    progress = FALSE,
    show_col_types = FALSE,
    locale = locale(encoding = "UTF-8"),
    name_repair = "check_unique"
  )
  stopif(nrow(problems(x)) > 0, "Unexpected CSV encoding or shape. Check the source schema.")
  if (!is.null(keep)) {
    require_cols(x, keep)
  }
  x
}

# Germany | Institute budgets and federal health grants --------------------

de_budget <- function(asof) {
  b <- fetch(paste0("national/", asof, "/BMFTR_122"), de_table_url)
  z <- as.matrix(strict_csv(b, heads = FALSE))
  headrow <- which(z[, 1] == "Einrichtung")
  stopif(
    length(headrow) != 1 ||
      headrow < 4 ||
      !any(grepl("institutionelle Förderung", z[, 1], fixed = TRUE)),
    "BMFTR table 1.2.2 header changed."
  )
  rel <- str_squish(z[which(str_detect(z[, 1], "^Letzte Aktualisierung:")), 1])
  m <- str_match(rel, "(\\d{1,2})[.]\\s+(\\S+)\\s+(\\d{4})")
  mo <- match(
    m[, 3],
    c(
      "Januar",
      "Februar",
      "März",
      "April",
      "Mai",
      "Juni",
      "Juli",
      "August",
      "September",
      "Oktober",
      "November",
      "Dezember"
    )
  )
  stopif(length(mo) != 1 || anyNA(mo), "Invalid BMFTR update date")
  rel <- sprintf("%s-%02d-%02d", m[, 4], mo, as.integer(m[, 2]))
  stopif(rel > asof, "A later German budget revision cannot be backdated.")
  types <- str_extract(z[headrow - 3, -1], "^(IST|SOLL)")
  yrs <- suppressWarnings(as.integer(z[headrow - 2, -1]))
  roles <- z[headrow - 1, -1]
  stopif(
    anyNA(yrs) ||
      anyNA(types) ||
      any(z[headrow, -1] != "Mio. Euro") ||
      !setequal(roles, c("Insgesamt", "Bund", "Länder")),
    "BMFTR status, units or fiscal years changed"
  )
  v <- c(de_entities$id[1:6], "DFG", "MPG", "HGF", "FhG", "LEIB")
  data <- map_dfr(v, function(tag) {
    hit <- if (tag == "LEIB") {
      which(startsWith(z[, 1], "Einrichtungen der Leibniz"))
    } else {
      which(str_detect(z[, 1], fixed(paste0("(", tag, ")"))))
    }
    stopif(length(hit) != 1, "Check the German institute code ", tag)
    a <- z[hit, -1]
    a[a %in% c("-", "y", ".", "…")] <- NA_character_
    tibble(
      id = tag,
      reported_name = str_squish(z[hit, 1]),
      year = yrs,
      basis = types,
      part = roles,
      eur = round(num_strict(sub(",", ".", a, fixed = TRUE), "BMFTR 1.2.2") * 1e6)
    ) |>
      filter(year >= 2016)
  }) |>
    mutate(part = c(Insgesamt = "total", Bund = "federal", "Länder" = "states")[part]) |>
    pivot_wider(names_from = part, values_from = eur) |>
    mutate(updated = rel) |>
    arrange(year, match(id, v))
  check_unique(data, c("id", "year"))
  stopif(
    anyNA(data) ||
      any(data$total <= 0) ||
      any(abs(data$federal + data$states - data$total) > 100001),
    "German federal and state shares do not reconcile within the published 0.1 million rounding."
  )
  list(table = data, sha = hsh_raw(b), updated = rel)
}
# The catalogue exposes a public form and a CSV export for that search. Keep its temporary
# session for those two requests only. Search all projects, including completed ones.
foe_request <- function(from) {
  jar <- tempfile()
  on.exit(unlink(jar), add = TRUE)
  req <- request(foe_url) |>
    req_cookie_preserve(jar) |>
    req_user_agent("AcademicGovernmentMonitor/4.0 (public research reporting)") |>
    req_timeout(100)
  a <- req |>
    req_body_form(
      actionMode = "searchlist",
      suche.detailSuche = "true",
      suche.nurVerbund = "N",
      suche.lfdVhb = "N",
      suche.ZeSt = "ZE",
      "suche.lpsysSuche[0]" = "AA%",
      "suche.laufzeitVonSuche[0]" = format(first_day(from), "%d.%m.%Y"),
      suche.ausdruckSuchParam = "0",
      submitAction = "Detailsuche starten"
    ) |>
    req_perform()
  page <- iconv(rawToChar(resp_body_raw(a)), from = "ISO-8859-15", to = "UTF-8")
  n <- str_match(
    str_squish(xml_text(read_html(page, encoding = "UTF-8"))),
    "Suchergebnis\\s*\\(([0-9.]+)\\s+Treffer"
  )[, 2]
  n <- as.integer(gsub(".", "", n, fixed = TRUE))
  stopif(
    !is.finite(n) || n <= 0 || !str_detect(page, "presentationType=csv"),
    "No usable Förderkatalog result or export."
  )
  pause_host("foerderportal.bund.de", .55)
  b <- req |> req_url_query(actionMode = "print", presentationType = "csv") |> req_perform()
  stopif(!grepl("csv", resp_content_type(b)), "Förderkatalog returned a page instead of a CSV.")
  list(total = n, bytes = resp_body_raw(b))
}

foe_parse <- function(src, months) {
  txt <- iconv(rawToChar(src$bytes), from = "ISO-8859-15", to = "UTF-8")
  # Formula-wrapped text and a final empty column are features of the official download.
  txt <- gsub('(^|[;\\n])="', '\\1"', txt, perl = TRUE)
  tmp <- strict_csv(I(txt), heads = FALSE)
  header <- as.character(unlist(tmp[1, ], use.names = FALSE))
  pos <- c(1, 2, 6, 8, 11, 18, 19, 20, 21, 22, 23, 26)
  keys <- c(
    "FKZ",
    "Ressort",
    "Förderempfänger /Auftragnehmer",
    "Stadt/Gemeinde",
    "Staat",
    "Thema des geförderten Vorhabens",
    "Leistungsplansystematik",
    "Klartext Leistungsplansystematik",
    "Laufzeit von",
    "Laufzeit bis",
    "Förder- / Auftragssumme (Anteil des Bundes) in EUR",
    "Förderart"
  )
  stopif(
    !identical(header[pos], keys) || nrow(tmp) - 1L != src$total,
    "German grant export does not match its count or column definitions."
  )
  x <- tmp[-1, pos]
  names(x) <- c(
    "reference",
    "ministry",
    "recipient",
    "city",
    "country",
    "title",
    "code",
    "programme",
    "start",
    "end",
    "amount",
    "route"
  )
  parse_day <- function(x) as.character(as.Date(x, "%d.%m.%Y"))
  x <- x |>
    mutate(
      start = parse_day(start),
      end = parse_day(end),
      month = ym(start),
      recipient = clean(recipient),
      city = clean(city),
      eur = num_strict(
        sub(",", ".", gsub(".", "", amount, fixed = TRUE), fixed = TRUE),
        "Förderkatalog"
      )
    ) |>
    select(-amount)
  check_unique(x, "reference")
  stopif(
    anyNA(x[c("recipient", "start", "end", "code", "country", "eur", "route")]) ||
      any(x$eur < 0) ||
      any(!startsWith(x$code, "AA")) ||
      any(x$start > x$end),
    "Unexpected German grant scope or value"
  )
  # Restrict to the first date in the window locally too, in case the portal returns overlapping dates.
  x <- x |>
    left_join(
      filter(de_entities, !is.na(recipient)) |> select(id, recipient, city),
      by = c("recipient", "city"),
      relationship = "many-to-one"
    ) |>
    mutate(
      reason = case_when(
        !month %in% months ~ "Outside 48 months",
        country != "Deutschland" ~ "Foreign recipient",
        route != "Direkte Projektförderung" ~ "Not direct",
        eur <= 0 ~ "No positive amount",
        TRUE ~ "In scope"
      ),
      url = paste0(
        foe_url,
        "?actionMode=searchlist&suche.detailSuche=false&suche.schnellSuche=",
        vapply(reference, utils::URLencode, character(1), reserved = TRUE)
      )
    ) |>
    arrange(start, reference)
  active <- filter(x, reason == "In scope")
  stopif(
    !setequal(months, unique(active$month)) || !all(c(five_ids, "CHAR") %in% active$id),
    "Incomplete 48-month German project coverage or changed recipient name. Verify the federal catalogue."
  )
  x
}

foe_pull <- function(asof, months) {
  key <- paste("national", asof, "federal_health_AA", months[1], sep = "/")
  cache_eval(key, function() {
    for (i in 1:3) {
      obj <- tryCatch(
        {
          src <- foe_request(months[1])
          list(table = foe_parse(src, months), total = src$total, sha = hsh_raw(src$bytes))
        },
        error = function(e) e
      )
      if (!inherits(obj, "error")) {
        return(obj)
      }
      if (i < 3) Sys.sleep(2^i)
    }
    stop("Germany: ", conditionMessage(obj), call. = FALSE)
  })
}


# France | Operator budgets, research registry and ANR grants --------------

# France's Direction du Budget publishes LFI (initial law) and PLF (original bill)
# side by side. Use CP only. A proposal is never relabelled as a subsequent law.
plf_pull <- function(asof) {
  prefix <- paste0("national/", asof, "/plf/")
  cat <- decode(
    fetch(
      paste0(prefix, "register"),
      plf_root,
      list(where = 'search("opérateurs") and search("subventions")', limit = 100)
    ),
    FALSE
  )
  stopif(cat$total_count != length(cat$results), "French budget catalogue response incomplete")
  ids <- map_chr(cat$results, "dataset_id")
  candidates <- grep(
    "^plf-[0-9]{4}-pap-operateurs-subventions-lfi-n-1-et-plf-n$",
    ids,
    value = TRUE
  )
  stopif(!length(candidates), "No operator subsidy table in the French budget catalogue.")
  id <- sort(candidates, decreasing = TRUE)[1]
  year <- as.integer(substr(id, 5, 8))
  stopif(year > as.integer(substr(asof, 1, 4)) + 1L, "Unexpected French draft vintage")
  series <- c(
    subsidy = id,
    detail = paste0("plf-", year, "-pap-operateurs-details-des-subventions-par-operateur"),
    capex = paste0("plf-", year, "-operateurs-budgets-initiaux-situation-patrimoniale"),
    payment = paste0("plf-", year, "-operateurs-budgets-initiaux-depenses-recettes")
  )
  files <- imap(series, function(code, key) {
    endpoint <- paste0(plf_root, "/", code)
    info <- decode(fetch(paste0(prefix, code, "/metadata"), endpoint), FALSE)
    fields <- info$metas$default
    stopif(
      !identical(info$dataset_id, code) || substr(fields$modified, 1, 10) > asof,
      "Check French budget vintage"
    )
    buf <- fetch(paste0(prefix, code, "/csv"), paste0(endpoint, "/exports/csv"))
    tab <- strict_csv(buf)
    stopif(!nrow(tab) || nrow(tab) != fields$records_count, "Incomplete PLF export ", key)
    list(
      tab = tab,
      record = tibble(
        dataset = key,
        year = year,
        updated = substr(fields$modified, 1, 10),
        url = paste0(endpoint, "/exports/csv"),
        count = nrow(tab),
        sha256 = hsh_raw(buf)
      )
    )
  })
  idmap <- tibble(
    id = c("Inserm", "INCa", "ANR", "CNRS"),
    siren = c("180036048", "187512777", "130002504", "180089013")
  )
  filter_plf <- function(tab) {
    require_cols(tab, c("programme", "operateur"))
    tab |>
      mutate(
        id = c(INSERM = "Inserm", INCA = "INCa", ANR = "ANR", CNRS = "CNRS")[toupper(word(
          operateur,
          1
        ))]
      ) |>
      filter(!is.na(id), programme == "172" | (programme == "204" & id == "INCa"))
  }
  sel <- filter_plf(files$subsidy$tab)
  check_unique(sel, c("programme", "id"))
  stopif(nrow(sel) != 5 || !all(idmap$id %in% sel$id), "Unexpected French operator/programme lines")
  details <- filter_plf(files$detail$tab) |>
    group_by(programme, id) |>
    summarise(
      scsp = sum(num_strict(cp_scsp_32_ventiles_vers_les_operateurs, "SCSP details"), na.rm = TRUE),
      t6 = sum(
        num_strict(cp_transferts_t6_ventiles_vers_les_operateurs, "Transfer details"),
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  lines <- map_dfr(c("scsp_32", "transferts_t6"), function(channel) {
    a <- num_strict(sel[[paste0("lfi_n_1_cp_", channel)]], "LFI")
    b <- num_strict(sel[[paste0("plf_n_cp_", channel)]], "PLF")
    stopif(
      length(a) != 5 || length(b) != 5 || anyNA(c(a, b)) || any(c(a, b) < 0),
      "French CP credits missing or negative"
    )
    sel |>
      transmute(
        id,
        operator = operateur,
        programme,
        category = if (channel == "scsp_32") "Operating subsidy" else "Transfer",
        lfi_year = year - 1L,
        lfi_eur = a,
        plf_year = year,
        plf_eur = b
      ) |>
      left_join(details, by = c("programme", "id"), relationship = "one-to-one") |>
      mutate(detail_eur = if (channel == "scsp_32") scsp else t6) |>
      select(-scsp, -t6)
  })
  stopif(
    anyNA(lines$detail_eur) || any(abs(lines$detail_eur - lines$plf_eur) > .01),
    "PLF action-level detail does not reconcile."
  )
  cleaned <- function(t) {
    require_cols(t, "siren_si_un_seul_operateur")
    t |>
      mutate(siren = sub("[.]0+$", "", siren_si_un_seul_operateur)) |>
      inner_join(idmap, by = "siren", relationship = "one-to-one")
  }
  investment <- paste0("sp_emplois_investissements_bi_", year - 1L)
  init <- cleaned(files$capex$tab) |>
    transmute(
      id,
      siren,
      year = year - 1L,
      investment_eur = num_strict(.data[[investment]], "Investment")
    ) |>
    arrange(match(id, idmap$id))
  plan <- cleaned(files$payment$tab) |> filter(id == "Inserm")
  number <- function(key) num_strict(plan[[paste0("ep_depenses_", key)]], "EPST spending")
  k <- paste0("bi_", year - 1L, "_")
  cp <- paste0("cp_", k)
  amounts <- c(
    number(paste0(k, "personnel")),
    number(paste0(cp, "fonctionnement_et_investissement_non_programme")),
    number(paste0(cp, "investissement_programme_et_autres_operations_en_capital")),
    number(paste0(cp, "total_depenses"))
  )
  stopif(
    nrow(init) != 4 ||
      anyNA(init) ||
      nrow(plan) != 1 ||
      length(amounts) != 4 ||
      anyNA(amounts) ||
      abs(sum(amounts[1:3]) - amounts[4]) > .01,
    "The French operator budgets do not reconcile."
  )
  payment <- tibble(
    id = "Inserm",
    year = year - 1L,
    category = c(
      "Staff",
      "Operations and unprogrammed investment",
      "Planned investment and other capital operations",
      "Total planned payment credits"
    ),
    eur = amounts
  )
  list(
    lines = arrange(lines, match(id, idmap$id), desc(programme), category),
    initial = init,
    payment = payment,
    files = map_dfr(files, "record"),
    site = paste0("https://data.economie.gouv.fr/explore/dataset/", id, "/information/")
  )
}

# Hash the registry values in ID order so sorting the tab or editing another
# sheet leaves the fixed 16 December 2026 reference population unchanged.
fr_registry_sha <- "2e12cf07d25e8744821906cfb2989731f140321055fc16eed6cdd8a8f507fa3b"
fr_cohort <- function(inputs = "inputs") {
  registry <- input_sheet("FR registry", inputs)
  check_unique(registry, "numero_national_de_structure")
  registry <- registry[order(registry$numero_national_de_structure, method = "radix"), ]
  rows <- do.call(paste, c(as.list(registry), sep = "\t"))
  fingerprint <- digest::digest(
    enc2utf8(paste(rows, collapse = "\n")),
    algo = "sha256",
    serialize = FALSE
  )
  stopif(
    !identical(fingerprint, fr_registry_sha),
    "Restore the original FR registry tab for the fixed 16 December 2026 RNSR roster."
  )
  r <- registry |>
    transmute(
      rnsr = numero_national_de_structure,
      unit = libelle,
      created = as.integer(annee_de_creation),
      sponsor = sigles_des_tutelles,
      siret = siret_des_tutelles,
      uai = uai_des_tutelles,
      domains = code_domaine_scientifique,
      medicine = str_detect(coalesce(domains, ""), "(^|,)5(,|$)"),
      inserm = str_detect(coalesce(siret, ""), "(^|,)180036048[0-9]{5}(,|$)"),
      multiple = map_lgl(
        strsplit(coalesce(siret, ""), ",", fixed = TRUE),
        ~ n_distinct(substr(.x[nchar(.x) == 14], 1, 9)) > 1L
      ),
      eligible = medicine & coalesce(created < 2024L, FALSE)
    ) |>
    arrange(rnsr)
  check_unique(r, "rnsr")
  stopif(
    nrow(r) != 4760 ||
      sum(r$eligible) != 1453 ||
      sum(r$eligible & r$inserm) != 423 ||
      any(r$inserm != str_detect(coalesce(r$uai, ""), "(^|,)0755364Y(,|$)")),
    "French registry checksum or agency mapping changed"
  )
  r
}

# Download the *same* DGDS vintage for both files. Never infer a legal recipient
# from the spelling of the partner. ANR sometimes reports a joint unit by name.
anr_sources <- function(asof, cut) {
  raw <- fetch(paste0("national/", asof, "/anr/metadata"), anr_url)
  meta <- decode(raw, FALSE)
  stopif(
    !identical(meta$id, "60ca2086030c7b7e52e2c02e") || isTRUE(meta$archived),
    "Unexpected ANR dataset"
  )
  items <- map_dfr(meta$resources, function(q) {
    tibble(
      url = q$url,
      title = tolower(q$title),
      size = as.numeric(scalar(q$filesize, NA_real_)),
      checksum = scalar(q$checksum$value),
      alg = scalar(q$checksum$type)
    )
  })
  r <- str_match(
    items$title,
    "^anr-dgds-depuis-2010-projets-finances-([0-9]{8})-(projets|partenaires)[.]csv$"
  )
  tab <- items |>
    mutate(released = as.character(as.Date(r[, 2], "%Y%m%d")), member = r[, 3]) |>
    filter(!is.na(member))
  stopif(
    nrow(tab) != 2 ||
      n_distinct(tab$member) != 2 ||
      n_distinct(tab$released) != 1 ||
      any(!str_detect(tab$url, "^https://static[.]data[.]gouv[.]fr/")) ||
      anyNA(tab[c("released", "size")]),
    "Expected one matched ANR CSV pair from data.gouv.fr."
  )
  rel <- as.Date(tab$released[1])
  stopif(
    rel > as.Date(asof) || rel <= last_day(cut) || rel < as.Date(asof) - 65,
    "The ANR release is outside the allowed window."
  )
  tab
}

anr_member <- function(files, k, cols) {
  r <- files[files$member == k, ]
  cache_eval(
    paste0(
      "national/anr/",
      digest::digest(r$url, serialize = FALSE, algo = "sha256"),
      "_",
      k,
      "_v1"
    ),
    function() {
      b <- get_bytes(r$url)
      stopif(length(b) != r$size, "Partial ANR ", k, " file")
      if (!is.na(r$checksum) && r$alg %in% c("sha1", "sha256", "md5")) {
        stopif(
          digest::digest(b, algo = r$alg, serialize = FALSE) != r$checksum,
          "ANR resource checksum mismatch"
        )
      }
      # Read just the reporting keys, dates and amounts, omitting abstracts and investigator fields.
      f <- tempfile(fileext = ".csv")
      on.exit(unlink(f), add = TRUE)
      writeBin(b, f)
      z <- strict_csv(f, cols)
      list(table = z, sha = hsh_raw(b))
    }
  )
}

anr_tables <- function(project, partner, months, reg) {
  p <- project |>
    transmute(
      project = Projet.Code_Decision,
      call_year = as.integer(AAP.Edition),
      start = as.character(as.Date(.data[["Projet.T0 scientifique"]], "%Y-%m-%d")),
      month = ym(start),
      project_eur = num_strict(Projet.Montant.AF.Aide_allouee.ANR, "ANR project")
    )
  a <- partner |>
    transmute(
      project = Projet.Code_Decision,
      reference = Projet.Partenaire.Code_Decision,
      applicant = Projet.Partenaire.Nom_organisme,
      rnsr = Projet.Partenaire.Code_RNSR,
      country = Projet.Partenaire.Adresse.Pays,
      eur = num_strict(Projet.Partenaire.Aide_allouee.ANR, "ANR award"),
      source = Projet.Partenaire.Financement.Source
    )
  check_unique(p, "project")
  check_unique(a, "reference")
  key_mismatch <- !startsWith(a$reference, paste0(a$project, "-"))
  stopif(
    any(key_mismatch & coalesce(a$eur, 0) > 0) || any(a$eur < 0, na.rm = TRUE),
    "ANR partner key or amount invalid"
  )
  ps <- a |>
    group_by(project) |>
    summarise(
      partners = n(),
      reported_partners = sum(!is.na(eur)),
      partners_eur = sum(eur, na.rm = TRUE),
      .groups = "drop"
    )
  j <- full_join(p, ps, by = "project", relationship = "one-to-one")
  stopif(
    any(is.na(j$call_year) & j$partners_eur > 0, na.rm = TRUE) ||
      any(is.na(j$month) & j$call_year >= as.integer(substr(months[1], 1, 4)), na.rm = TRUE),
    "Positive unmatched ANR funding or missing recent T0 date"
  )
  recent <- j |>
    filter(month %in% months) |>
    mutate(
      difference = partners_eur - project_eur,
      flag = case_when(
        is.na(project_eur) ~ "No ANR project amount",
        abs(difference) > .01 ~ "Amounts differ",
        TRUE ~ "Reconciled"
      )
    ) |>
    arrange(start, project)
  stopif(
    anyNA(recent$partners) || !setequal(recent$month, months),
    "Missing project references or periods in the ANR export."
  )
  # Keep every in-window partner for independent tie-outs. The partner amount always wins.
  x <- a |>
    inner_join(
      select(recent, project, month, start, call_year, flag),
      by = "project",
      relationship = "many-to-one"
    ) |>
    left_join(
      select(reg, rnsr, eligible, inserm),
      by = "rnsr",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      reason = case_when(
        is.na(country) | country != "France" ~ "Other or unknown location",
        is.na(source) | source != "ANR" ~ "Not ANR funded",
        is.na(eur) ~ "Unreported amount",
        eur <= 0 ~ "No positive amount",
        is.na(rnsr) ~ "No registry ID",
        is.na(eligible) ~ "Outside frozen roster",
        !eligible ~ "Outside fixed field or formation year",
        TRUE ~ "In scope"
      ),
      url = paste0("https://anr.fr/Projet-", project)
    ) |>
    arrange(start, reference)
  stopif(
    any(x$reason == "Unreported amount"),
    "A domestic ANR-funded row is missing its partner value."
  )
  audit <- tibble(
    projects = nrow(p),
    partners = nrow(a),
    nonfunded_key_mismatches = sum(key_mismatch),
    unmatched_projects = sum(is.na(j$call_year)),
    unmatched_eur = sum(j$partners_eur[is.na(j$call_year)], na.rm = TRUE),
    undated_projects = sum(is.na(p$start)),
    undated_project_eur = sum(p$project_eur[is.na(p$start)], na.rm = TRUE),
    window_projects = nrow(recent),
    window_partners = nrow(x),
    discrepant_projects = sum(recent$flag == "Amounts differ"),
    discrepancy_eur = sum(recent$difference[recent$flag == "Amounts differ"]),
    missing_project_eur = sum(is.na(recent$project_eur))
  )
  list(data = x, projects = recent, audit = audit)
}

anr_pull <- function(asof, months, registry) {
  files <- anr_sources(asof, tail(months, 1))
  p <- anr_member(
    files,
    "projets",
    c(
      "Projet.Code_Decision",
      "AAP.Edition",
      "Projet.T0 scientifique",
      "Projet.Montant.AF.Aide_allouee.ANR"
    )
  )
  a <- anr_member(
    files,
    "partenaires",
    c(
      "Projet.Code_Decision",
      "Projet.Partenaire.Code_Decision",
      "Projet.Partenaire.Nom_organisme",
      "Projet.Partenaire.Code_RNSR",
      "Projet.Partenaire.Adresse.Pays",
      "Projet.Partenaire.Aide_allouee.ANR",
      "Projet.Partenaire.Financement.Source"
    )
  )
  y <- anr_tables(p$table, a$table, months, registry)
  y$files <- files |> mutate(sha256 = if_else(member == "projets", p$sha, a$sha))
  y
}

# Eurostat GBARD. Missing values stay missing. Budget objectives are intentionally
# separate from medical sciences classified under the general advancement of knowledge.

# Health budget data and source checks -------------------------------------

gb_pull <- function(asof) {
  b <- fetch(paste0("national/", asof, "/gbard"), gb_url, gb_query)
  x <- decode(b, FALSE)
  dims <- unlist(x$id)
  sizes <- as.integer(unlist(x$size))
  stopif(
    !setequal(dims, c("freq", "nabs07", "unit", "geo", "time")) ||
      length(sizes) != length(dims) ||
      !identical(x$source, "ESTAT"),
    "Check Eurostat budget dimensions"
  )
  vals <- unlist(x$value, use.names = TRUE)
  status <- unlist(x$status, use.names = TRUE)
  pos <- as.numeric(names(vals))
  stopif(
    !length(vals) || length(pos) != length(vals) || anyNA(pos) || any(pos < 0 | pos >= prod(sizes)),
    "Expected sparse Eurostat JSON-stat data"
  )
  axes <- setNames(vector("list", length(dims)), dims)
  for (j in rev(seq_along(dims))) {
    index <- unlist(x$dimension[[dims[j]]]$category$index)
    stopif(
      length(index) != sizes[j] || !setequal(as.integer(index), seq_len(sizes[j]) - 1L),
      "Unexpected GBARD category index"
    )
    axes[[j]] <- names(index)[match(pos %% sizes[j], index)]
    pos <- pos %/% sizes[j]
  }
  flags <- if (length(status)) unname(status[names(vals)]) else rep("", length(vals))
  a <- as_tibble(axes) |>
    mutate(
      flag = coalesce(as.character(flags), ""),
      eur = round(as.numeric(vals) * 1e6),
      updated = substr(x$updated, 1, 10)
    ) |>
    filter(geo %in% c("EU27_2020", names(eu27)))
  stopif(
    !all(a$freq == "A" & a$unit == "MIO_EUR") ||
      !setequal(a$nabs07, gb_query$nabs07) ||
      anyNA(a) ||
      any(a$updated > asof) ||
      any(a$eur < 0),
    "Eurostat budget series missing or inconsistent"
  )
  z <- a |>
    transmute(country = geo, year = as.integer(time), objective = nabs07, eur, flag, updated) |>
    arrange(year, country, objective)
  check_unique(z, c("country", "year", "objective"))
  list(table = z, sha = hsh_raw(b), updated = unique(z$updated))
}

health_pull <- function(report, asof, inputs = "inputs") {
  cut <- europe_end(report)
  months <- months_to(cut, 48L)
  message("Refreshing domestic health grants and budget tables. Grant cutoff ", cut)
  lookup <- fr_cohort(inputs)
  de <- de_budget(asof)
  grants <- foe_pull(asof, months)
  anr <- anr_pull(asof, months, lookup)
  gb <- gb_pull(asof)
  sources <- bind_rows(
    tibble(
      dataset = "German institutes",
      updated = de$updated,
      url = de_table_url,
      count = nrow(de$table),
      sha256 = de$sha
    ),
    tibble(
      dataset = "German health grants",
      updated = asof,
      url = foe_url,
      count = grants$total,
      sha256 = grants$sha
    ),
    anr$files |>
      transmute(
        dataset = paste("ANR", member),
        updated = released,
        url,
        count = if_else(member == "projets", anr$audit$projects, anr$audit$partners),
        sha256
      ),
    tibble(
      dataset = "French registry",
      updated = "2026-12-16",
      url = fr_registry_url,
      count = nrow(lookup),
      sha256 = fr_registry_sha
    ),
    tibble(
      dataset = "EU health budgets",
      updated = gb$updated,
      url = gb_url,
      count = nrow(gb$table),
      sha256 = gb$sha
    )
  ) |>
    mutate(
      checked = asof,
      basis = case_when(
        dataset == "German health grants" ~ "Catalogue retrieval date",
        dataset == "French registry" ~ "Fixed roster release",
        TRUE ~ "Source update or extraction date"
      )
    )
  # Source counts for DE institutional and GBARD are normalized, selected observations.
  stopif(
    anyNA(sources) || any(sources$updated > asof) || !all(nchar(sources$sha256) == 64),
    "National source provenance incomplete"
  )
  list(
    cut = cut,
    months = months,
    checked = asof,
    de_budget = de$table,
    de_grants = grants$table,
    fr_registry = lookup,
    fr_grants = anr$data,
    fr_projects = anr$projects,
    fr_audit = anr$audit,
    gbard = gb$table,
    files = sources
  )
}

# Other domestic programmes ------------------------------------------------

# Some agencies and budget offices only publish PDF tables. On Windows and
# macOS use CRAN binaries. Missing optional readers never block the workbook.
prepare_country_reader <- function() {
  if (
    !requireNamespace("pdftools", quietly = TRUE) &&
      (.Platform$OS.type == "windows" || Sys.info()[["sysname"]] == "Darwin")
  ) {
    try(
      install.packages("pdftools", repos = "https://cloud.r-project.org", type = "binary"),
      silent = TRUE
    )
  }
}

agency_codes <- setdiff(names(eu27), c("FR", "DE"))
agency_read <- function(code, end, day, dictionary = programme_dictionary()) {
  if (code %in% c("BG", "IT", "LT") && !requireNamespace("pdftools", quietly = TRUE)) {
    stop("PDF source unavailable. The optional CRAN package pdftools is missing.")
  }
  b <- ag_get(code, day)
  parsers <- list(
    AT = at_parse,
    BE = be_parse,
    BG = bg_parse,
    HR = hr_parse,
    CY = cy_parse,
    CZ = cz_parse,
    DK = dk_parse,
    EE = ee_parse,
    FI = fi_parse,
    EL = el_parse,
    HU = hu_parse,
    IE = ie_parse,
    IT = it_parse,
    LV = lv_parse,
    LT = lt_parse,
    LU = lu_parse,
    MT = mt_parse,
    NL = nl_parse,
    PL = pl_parse,
    PT = pt_parse,
    RO = ro_parse,
    SK = sk_parse,
    SI = si_parse,
    ES = es_parse,
    SE = sw_parse
  )
  x <- parsers[[code]](b, end, day)
  m <- filter(dictionary, country == code)
  stopif(
    !nrow(x$data) ||
      any(x$data$country != code) ||
      !all(x$data$series %in% m$series) ||
      !any(x$data$series == m$series[m$primary]) ||
      !nrow(x$files) ||
      !nrow(x$audit) ||
      any(!str_detect(x$files$sha256, "^[a-f0-9]{64}$")) ||
      any(!is.finite(x$data$amount) & !x$data$series %in% c("EE_ETAG", "NL_NWO", "CY_RIF")) ||
      any(x$data$amount < 0 & x$data$series != "IE_RI", na.rm = TRUE),
    "Check domestic series and coverage for ",
    code
  )
  x
}

agency_bind <- function(l, day, failures = character()) {
  stopif(
    !setequal(c(names(l), names(failures)), agency_codes) ||
      anyDuplicated(c(names(l), names(failures))) > 0,
    "Missing country collection status"
  )
  blank <- ag_base("xx", "xx", "xx", "x", 0) |>
    mutate(status = "", scope = "", event = "", programme = "", subset = FALSE) |>
    slice(0)
  out <- list(
    data = bind_rows(blank, map_dfr(l, "data")),
    files = bind_rows(
      tibble(
        country = character(),
        file = character(),
        url = character(),
        rows = integer(),
        sha256 = character()
      ),
      map_dfr(l, "files")
    ),
    audit = bind_rows(
      tibble(
        country = character(),
        group = character(),
        published = integer(),
        screen = integer(),
        excluded = integer(),
        note = character()
      ),
      map_dfr(l, "audit")
    )
  )
  out$status <- tibble(
    country = agency_codes,
    checked = day,
    loaded = agency_codes %in% names(l),
    message = coalesce(unname(failures[agency_codes]), "")
  )
  out
}

agency_pull <- function(end, day) {
  prepare_country_reader()
  dictionary <- programme_dictionary()
  pulls <- set_names(agency_codes) |>
    map(function(code) {
      message("Domestic release ", code)
      safely(agency_read, quiet = TRUE)(code, end, day, dictionary)
    })
  failed <- keep(pulls, ~ !is.null(.x$error))
  errors <- map_chr(failed, function(result) {
    message <- str_squish(conditionMessage(result$error))
    if (
      inherits(result$error, "httr2_error") ||
        str_detect(str_to_lower(message), "token|api.?key|authorization|password|bearer")
    ) {
      return("Request failed. Check the source and local credentials.")
    }
    str_sub(message, 1, 180)
  })
  if (length(errors)) {
    message("Unavailable national series flagged in EU funding: ", toString(names(errors)))
  }
  agency_bind(map(pulls, "result") |> compact(), day, errors)
}

# Common national data requests and parsers --------------------------------

ag_get <- function(code, asof) {
  switch(
    code,
    AT = cache_eval(paste0("states/", asof, "/Austria"), function() fwf_raw(asof)),
    SE = sw_raw(asof),
    CZ = imap(cz_routes, ~ agn_fetch(asof, .y, paste0(cz_endpoint, .x))),
    ES = es_raw(asof),
    HR = agn_fetch(asof, "HR", hr_link),
    IE = ie_raw(asof),
    BE = be_raw(asof),
    BG = bg_raw(asof),
    LT = lt_raw(asof),
    MT = mt_raw(asof),
    LU = lu_raw(asof),
    EL = agn_fetch(asof, "EL", gr_info),
    RO = agn_fetch(asof, "RO", ro_info),
    HU = hu_raw(asof),
    IT = it_raw(asof),
    LV = lv_raw(asof),
    DK = list(
      external = agn_fetch(asof, "DK_ext", dk_off),
      capital = agn_fetch(asof, "DK_cap", dk_cap),
      budget = agn_fetch(asof, "DK_budget", dk_budget)
    ),
    SI = si_download(asof),
    EE = ee_raw(asof),
    PT = pt_raw(asof),
    CY = cy_raw(asof),
    PL = pl_grab(asof),
    FI = agn_fetch(asof, "FI", fi_link),
    NL = nl_raw(asof),
    SK = sk_raw(asof),
    stop("Unknown country ", code)
  )
}

api_open_read <- function(url, k, query = list()) {
  r <- request(url) |>
    req_user_agent("AcademicGovernmentMonitor/5.0 (public research reporting)") |>
    req_timeout(260) |>
    req_retry(max_tries = 3)
  if (length(query)) {
    r <- do.call(req_url_query, c(list(r), query))
  }
  pause_host(sub("^https?://([^/]+).*", "\\1", url), 1)
  req_auth_bearer_token(r, k) |> req_perform() |> resp_body_raw()
}

agn_fetch <- function(asof, nm, url) {
  key <- paste0("states/", asof, "/ag_", nm, "_", substr(hsh_raw(charToRaw(url)), 1, 9))
  fetch(key, url, spacing = .85)
}
# Separate ledgers, with local-currency award values in units. These measures overlap.
ag_num <- function(x, description) {
  v <- num_strict(x, description)
  stopif(any(!is.finite(v)), description, " has an undisclosed amount.")
  v
}

ag_base <- function(
  cn,
  tag,
  ref,
  period,
  amount,
  org = NA_character_,
  org_id = NA_character_,
  link = NA_character_
) {
  tibble(
    country = cn,
    series = tag,
    reference = as.character(ref),
    period = as.character(period),
    amount = as.numeric(amount),
    currency = switch(cn, SE = "SEK", CZ = "CZK", PL = "PLN", DK = "DKK", "EUR"),
    institution = org,
    institution_id = as.character(org_id),
    url = link
  )
}

ag_file <- function(country, code, url, b, n) {
  tibble(country, file = code, url, rows = n, sha256 = hsh_raw(b))
}

ag_read <- function(b, keep, locale = readr::locale(encoding = "UTF-8")) {
  p <- do.call(cols_only, setNames(rep(list(col_character()), length(keep)), keep))
  x <- read_csv(
    b,
    col_types = p,
    na = "",
    trim_ws = TRUE,
    num_threads = 1,
    progress = FALSE,
    show_col_types = FALSE,
    name_repair = "check_unique",
    locale = locale
  )
  require_cols(x, keep)
  stopif(nrow(problems(x)) > 0, "Review agency CSV encoding and layout")
  x
}

ag_window <- function(y) months_to(europe_end(y), 48L)
ag_year <- function(asof) as.integer(substr(asof, 1, 4))
px_load <- function(b, day, expected) {
  x <- decode(b, FALSE)$dataset
  sz <- as.integer(unlist(x$dimension$size))
  keys <- unlist(x$dimension$id)
  stopif(
    !identical(keys, expected) || length(x$value) != prod(sz) || substr(x$updated, 1, 10) > day,
    "Invalid JSON-stat dimensions or date."
  )
  dict <- map(keys, function(d) {
    a <- unlist(x$dimension[[d]]$category$index)
    stopif(!setequal(as.integer(a), seq_along(a) - 1L), "Invalid JSON-stat code order")
    names(a)[order(a)]
  })
  vals <- map_dbl(x$value, ~ as.numeric(scalar(.x, NA_real_)))
  expand_grid(!!!setNames(dict, keys)) |> mutate(value = vals, updated = substr(x$updated, 1, 10))
}

read_annex <- function(bytes, ext = ".xlsx", sheet = 1) {
  file <- tempfile(fileext = ext)
  on.exit(unlink(file))
  writeBin(bytes, file)
  suppressMessages(as.matrix(readxl::read_excel(
    file,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )))
}

ag_index <- function(b, url) {
  nodes <- xml_find_all(read_html(b, encoding = "UTF-8"), "//a[@href]")
  tibble(label = clean(xml_text(nodes)), url = xml_attr(nodes, "href")) |>
    filter(nzchar(url), !grepl("^(#|javascript:|mailto:)", url)) |>
    distinct()
}

# Austria | FWF ------------------------------------------------------------

fwf_info <- "https://www.fwf.ac.at/en/discover/open-api"
fwf_api <- "https://openapi.fwf.ac.at/indexes/projects/documents"
fwf_key <- "https://openapi.fwf.ac.at/fwfkey"
fwf_fields <- paste(
  c(
    "id",
    "_date.approvaldate",
    "_date.startdate",
    "_long.approvedamount",
    "_str.grantdoi",
    "_str.url",
    "_list.researchareas.en",
    "_list.researchinstitutes",
    "_str.status.en",
    "_str.program.en",
    "_str.principalinvestigator.researchinstitute.name",
    "_str.principalinvestigator.researchinstitute.ror"
  ),
  collapse = ","
)
fwf_raw <- function(asof) {
  key <- trimws(rawToChar(get_bytes(fwf_key)))
  stopif(
    nchar(key) < 10L || nchar(key) > 500L || str_detect(key, "[<>]"),
    "See FWF Open API for read access."
  )
  chunks <- list()
  offset <- 0L
  repeat {
    message("FWF project index at offset ", offset)
    b <- api_open_read(fwf_api, key, list(limit = 1000L, offset = offset, fields = fwf_fields))
    j <- decode(b, FALSE)
    if (offset == 0L) {
      total <- j$total
    }
    stopif(
      j$total != total || j$offset != offset || !length(j$results) || j$limit != 1000L,
      "The FWF index changed during collection. Retry the complete pull."
    )
    chunks[[length(chunks) + 1L]] <- b
    offset <- offset + length(j$results)
    if (offset >= total) break
  }
  stopif(offset != total, "FWF page count disagrees with the public API")
  chunks
}

at_parse <- function(b, end, day) {
  docs <- map(b, decode)
  files <- imap_dfr(
    b,
    ~ ag_file(
      "AT",
      paste0("FWF_", .y),
      paste0(fwf_api, "?limit=1000&offset=", 1000L * (.y - 1), "&fields=", fwf_fields),
      .x,
      nrow(docs[[.y]]$results)
    )
  )
  a <- map_dfr(docs, function(j) {
    j$results |>
      transmute(
        id = id,
        doi = .data[["_str.grantdoi"]],
        approved = .data[["_date.approvaldate"]],
        status = .data[["_str.status.en"]],
        funding = as.numeric(.data[["_long.approvedamount"]]),
        areas = map_chr(.data[["_list.researchareas.en"]], join_txt),
        health = map_lgl(
          .data[["_list.researchareas.en"]],
          ~ "Human Medicine, Health Sciences" %in% .x
        ),
        host = .data[["_str.principalinvestigator.researchinstitute.name"]],
        programme = .data[["_str.program.en"]],
        url = .data[["_str.url"]]
      )
  })
  check_unique(a, "id")
  stopif(
    nrow(a) != docs[[1]]$total ||
      any(map_dbl(docs, "total") != nrow(a)) ||
      max(ym(a$approved), na.rm = TRUE) < europe_end(end),
    "FWF release issue or coverage break"
  )
  x <- a |> filter(ym(approved) %in% ag_window(end), health)
  check_unique(x, "doi")
  stopif(
    any(!x$status %in% c("Ended", "Ongoing", "Pending", "Withdrawn")),
    "Review FWF project statuses"
  )
  x <- x |> filter(status != "Withdrawn")
  g <- ag_base(
    "AT",
    "AT_FWF",
    x$doi,
    ym(x$approved),
    ag_num(x$funding, "FWF"),
    x$host,
    link = x$url
  ) |>
    mutate(event = x$approved, scope = x$areas, programme = x$programme, status = x$status)
  list(
    data = g,
    files = files,
    audit = tibble(
      country = "AT",
      group = "FWF health approvals",
      published = nrow(a),
      screen = nrow(g),
      excluded = sum(a$health & a$status == "Withdrawn" & ym(a$approved) %in% ag_window(end)),
      note = "Full project amounts for the health tag. Exclusions count withdrawn awards within the tag and window."
    )
  )
}

# Belgium | BELSPO ---------------------------------------------------------

be_info <- "https://meri.belspo.be/site/gbard_en.stm"
be_prefix <- "https://meri.belspo.be/site/docs/GBARD/"
be_detail <- "https://meri.belspo.be/site/docs/CBPRD-dashboard.xlsx"
be_raw <- function(day) {
  files <- setNames(paste0(be_prefix, "tableau", 2:7, ".2.xls"), 2:7)
  list(
    files = files,
    pages = imap(files, ~ agn_fetch(day, paste0("BE_", .y), .x)),
    detail = agn_fetch(day, "BE_SCI", be_detail)
  )
}

be_parse <- function(b, end, day) {
  authorities <- c(
    "All authorities",
    "Federal",
    "Flemish",
    "French Community",
    "Walloon Region",
    "Brussels-Capital"
  )
  r <- imap_dfr(b$pages, function(bytes, k) {
    x <- read_annex(bytes, ".xls")
    i <- which(x[, 1] == "OBJECTIFS NABS")
    j <- which(x[, 1] == "7. Santé")
    stopif(
      length(i) != 1 ||
        length(j) != 1 ||
        !grepl(paste0("TABLEAU ", k, ".2"), x[1, 1], fixed = TRUE),
      "Check BELSPO budget objective table ",
      k
    )
    a <- tibble(
      table = k,
      authority = authorities[as.integer(k) - 1L],
      period = x[i, -1],
      v = x[j, -1]
    ) |>
      filter(str_detect(period, "^20[0-9]{2}i?$"), substr(period, 1, 4) >= "2016") |>
      mutate(
        year = substr(period, 1, 4),
        basis = if_else(endsWith(period, "i"), "Initial", "Final"),
        eur = ag_num(v, "MERI health") * 1e3
      )
    a
  })
  ctrl <- r |>
    group_by(period) |>
    summarise(n = n(), gap = sum(eur[table != "2"]) - eur[table == "2"], .groups = "drop")
  stopif(
    nrow(ctrl) < 2 || any(ctrl$n != 6L | abs(ctrl$gap) > 1),
    "Belgian health budgets do not tie to the national rollup."
  )
  a <- r |> filter(table != "2")
  d <- ag_base(
    "BE",
    ifelse(a$basis == "Final", "BE_HEALTH", "BE_PLAN"),
    a$table,
    a$year,
    a$eur,
    a$authority
  ) |>
    mutate(status = a$basis, scope = "NABS07")
  # The line-item dashboard can be older than the national summaries. Never overwrite a newer final.
  tab <- read_annex(b$detail, sheet = "Tous les articles budgétaires")
  stopif(
    !all(c("Allocation de base", "Année", "O&O", "Code NABS") %in% tab[1, ]),
    "BELSPO dashboard labels changed."
  )
  colnames(tab) <- tab[1, ]
  raw <- as_tibble(tab[-1, ])
  keep <- raw |>
    filter(.data[["Code NABS"]] == "07. Santé", substr(.data[["Année"]], 1, 4) >= "2016") |>
    transmute(
      period = .data[["Année"]],
      amount = as.numeric(.data[["O&O"]]) * 1000,
      label = .data[["Allocation de base"]]
    )
  common <- keep |>
    group_by(period) |>
    summarise(rollup = sum(amount), .groups = "drop") |>
    inner_join(filter(r, table == "2", basis == "Final", year >= "2019"), by = "period")
  stopif(
    !nrow(common) || anyNA(common$rollup) || any(abs(common$rollup - common$eur) > 1),
    "Belgian article values disagree with the current-price tables."
  )
  item <- raw |>
    filter(
      .data[["Allocation de base"]] == "Dotation Sciensano",
      substr(.data[["Année"]], 1, 4) >= "2019"
    ) |>
    transmute(
      period = .data[["Année"]],
      year = substr(period, 1, 4),
      amount = as.numeric(.data[["O&O"]]) * 1000
    )
  stopif(!nrow(item), "Check Sciensano budget label.")
  sci <- ag_base(
    "BE",
    ifelse(endsWith(item$period, "i"), "BE_SCI_I", "BE_SCI"),
    "Dotation Sciensano",
    item$year,
    item$amount,
    "Sciensano"
  ) |>
    mutate(
      status = if_else(endsWith(item$period, "i"), "Initial", "Final"),
      scope = "R&D component"
    )
  list(
    data = bind_rows(d, sci),
    files = bind_rows(
      imap_dfr(b$pages, ~ ag_file("BE", paste0("Meri_", .y), b$files[[.y]], .x, nrow(ctrl))),
      ag_file("BE", "Articles", be_detail, b$detail, nrow(raw))
    ),
    audit = tibble(
      country = "BE",
      group = c("MERI health", "Sciensano"),
      published = c(nrow(r), nrow(raw)),
      screen = c(nrow(d), nrow(sci)),
      excluded = NA_integer_,
      note = c(
        "Five authorities. In thousands of euros. Reconcile totals and article units.",
        "O&O component of the dotation. From 2019, when all common final releases agree. Article vintage can lag."
      )
    ),
    be_check = ctrl
  )
}

# Bulgaria | Academy of Sciences -------------------------------------------

bg_info <- "https://www.bas.bg/?page_id=280"
bg_raw <- function(day) {
  b <- agn_fetch(day, "BG_index", bg_info)
  y <- ag_index(b, bg_info) |>
    filter(str_detect(label, "^Отчет-на-БАН-за-20[0-9]{2}"), endsWith(tolower(url), ".pdf")) |>
    mutate(year = str_extract(label, "20[0-9]{2}")) |>
    arrange(desc(year)) |>
    slice_head(n = 2)
  check_unique(y, "year")
  stopif(
    nrow(y) != 2 || !all(startsWith(y$url, "https://www.bas.bg/")),
    "Check Bulgarian Academy annual report links"
  )
  urls <- setNames(y$url, y$year)
  list(meta = b, urls = urls, pages = imap(urls, ~ agn_fetch(day, paste0("BG_", .y), .x)))
}

bg_parse <- function(b, end, day) {
  r <- imap(b$pages, function(x, yr) {
    pages <- suppressMessages(pdftools::pdf_text(x))
    z <- str_squish(pages)
    rx <- paste0(
      "държавния бюджет на Република България за ",
      yr,
      " г[.] на БАН е утвърден трансфер в размер на ([0-9 ]+) (лв[.]|евро)"
    )
    m <- str_match(z, rx)
    i <- which(!is.na(m[, 2]))
    stopif(length(i) != 1L, "Check state budget transfer in the BAS annual report for ", yr)
    amount <- ag_num(gsub(" ", "", m[i, 2], fixed = TRUE), "BAS state transfer")
    d <- ag_base(
      "BG",
      "BG_BAS",
      "BAS",
      yr,
      amount,
      "Bulgarian Academy of Sciences",
      link = paste0(b$urls[[yr]], "#page=", i)
    ) |>
      mutate(
        currency = if (m[i, 3] == "евро") "EUR" else "BGN",
        status = "Original budget",
        programme = paste("Annual report page", i)
      )
    list(data = d, file = ag_file("BG", paste0("BAS_", yr), b$urls[[yr]], x, length(pages)))
  })
  list(
    data = map_dfr(r, "data"),
    files = bind_rows(
      ag_file("BG", "Annual reports", bg_info, b$meta, length(r)),
      map_dfr(r, "file")
    ),
    audit = tibble(
      country = "BG",
      group = "BAS",
      published = length(r),
      screen = length(r),
      excluded = NA_integer_,
      note = "State Budget Act transfer at adoption. Later adjustments excluded. Check reporting currency before calculating growth."
    )
  )
}

# Croatia | HRZZ -----------------------------------------------------------

hr_link <- "https://epp.hrzz.hr/sifarnici/?export=xml"
hr_info <- "https://hrzz.hr/en/funding/project-database/"
hr_parse <- function(b, end, day) {
  r <- xml_find_all(read_xml(b, options = c("NONET", "NOBLANKS")), "/projects/project")
  get <- function(tag) str_squish(xml_text(xml_find_first(r, paste0("./", tag))))
  d <- tibble(
    id = get("id"),
    code = get("code"),
    instrument = get("proposal_type"),
    call = get("proposal_call"),
    field = get("scie_area_en"),
    host = get("institution_en"),
    reported = get("financ_value"),
    dates = get("duration"),
    status = get("status")
  )
  # The research projects (IP) instrument is present across calls. Installation projects (UIP)
  # and fellowship programmes follow different schedules and are outside this screen.
  s <- d |>
    filter(
      instrument == "IP",
      grepl("Biomedicine and health sciences", field, fixed = TRUE),
      as.integer(substr(call, 1L, 4L)) >= ag_year(end) - 6L,
      as.integer(substr(call, 1L, 4L)) <= ag_year(end)
    ) |>
    distinct()
  check_unique(s, "id")
  check_unique(s, "code")
  stopif(
    any(!str_detect(s$reported, "^[0-9.]+,[0-9]{2} eur$")),
    "Review Croatian IP amounts and currency."
  )
  x <- ag_num(
    str_replace(str_remove_all(str_remove(s$reported, " eur$"), fixed(".")), fixed(","), "."),
    "HRZZ"
  )
  g <- ag_base("HR", "HR_IP", s$code, substr(s$call, 1, 4), x, s$host) |>
    mutate(scope = s$field, programme = s$call, event = s$dates, status = s$status)
  list(
    data = g,
    files = ag_file("HR", "HRZZ", hr_link, b, nrow(d)),
    audit = tibble(
      country = "HR",
      group = "HRZZ IP",
      published = nrow(d),
      screen = nrow(g),
      excluded = NA_integer_,
      note = "IP research projects tagged biomedicine and health. All current statuses. Compare recorded call cohorts."
    )
  )
}

# Cyprus | RIF via OpenAIRE ------------------------------------------------

cy_api <- "https://api.openaire.eu/graph/v4/projects?filter=funding.funder.shortname:RIF,startYear:"
cy_source <- "https://graph.openaire.eu/"
cy_raw <- function(asof) {
  # Only the CY Research and Innovation Foundation. A small number of sequential requests.
  # Do not use these indexed records as a census or treat the most recent thin year as a decline.
  yr <- ag_year(asof)
  yrs <- as.character((yr - 4):(yr - 1))
  map(setNames(yrs, yrs), function(y) {
    page <- function(i) {
      url <- paste0(cy_api, y, "&page_size=100&page=", i)
      fetch(paste0("states/", asof, "/CY_v4_", y, "_", i), url, spacing = 2.2)
    }
    b <- page(1L)
    n <- decode(b, FALSE)$header$numFound
    stopif(
      is.null(n) || n > 650,
      "Review OpenAIRE volume and access allowance before raising the request limit."
    )
    if (n <= 100) {
      return(list(b))
    }
    c(list(b), map(2:ceiling(n / 100), page))
  })
}

cy_parse <- function(b, end, day) {
  out <- imap(b, function(pages, y) {
    d <- map(pages, ~ decode(.x, FALSE))
    a <- map_dfr(d, function(v) {
      map_dfr(v$results, function(j) {
        f <- j$funding$funder
        tibble(
          ref = scalar(j$code),
          id = scalar(j$id),
          date = scalar(j$startDate),
          fund = scalar(f$shortname),
          jurisdiction = scalar(f$jurisdiction$code),
          currency = scalar(j$granted$currency),
          amount = scalar(j$granted$fundedAmount, NA_real_)
        )
      })
    })
    stopif(
      !all(map_dbl(d, ~ .x$header$numFound) == nrow(a)) ||
        !identical(map_int(d, ~ .x$header$page), seq_along(d)),
      "OpenAIRE counts changed between pages"
    )
    files <- imap_dfr(
      pages,
      ~ ag_file(
        "CY",
        paste0("RIF_", y, "_", .y),
        paste0(cy_api, y, "&page_size=100&page=", .y),
        .x,
        length(d[[.y]]$results)
      )
    )
    if (!nrow(a)) {
      return(list(file = files))
    }
    stopif(
      any(a$jurisdiction != "CY" | a$fund != "RIF" | substr(a$date, 1, 4) != y),
      "Check Cyprus RIF or dates"
    )
    check_unique(a, "id")
    g <- ag_base(
      "CY",
      "CY_RIF",
      a$ref,
      y,
      if_else(a$amount > 0 & a$currency == "EUR", a$amount, NA_real_),
      link = paste0("https://explore.openaire.eu/search/project?projectId=", a$id)
    ) |>
      mutate(event = a$date, scope = a$id)
    list(file = files, data = g)
  })
  g <- map_dfr(out, "data")
  check_unique(g, "reference")
  list(
    data = g,
    files = map_dfr(out, "file"),
    audit = g |>
      group_by(period) |>
      summarise(
        country = "CY",
        group = paste("RIF", first(period)),
        published = n(),
        screen = sum(is.finite(amount)),
        excluded = sum(!is.finite(amount)),
        note = "OpenAIRE indexed Cyprus RIF. Partial starts, positive EUR only. Not a census.",
        .groups = "drop"
      ) |>
      select(-period)
  )
}

# Czechia | IS VaVaI -------------------------------------------------------

cz_endpoint <- "https://backup.isvavai.cz/dokumenty/opendata/"
cz_info <- "https://www.isvavai.cz/opendata"
cz_routes <- c(czb = "CEA-prijemce.csv", czp = "CEP-projekty.csv", czo = "CEP-ucastnici.csv")
cz_parse <- function(b, end, day) {
  a <- ag_read(
    b$czb,
    c(
      "poskytovatel",
      "druh_podpory_kod",
      "rok",
      "stav_podpory",
      "identifikacni_kod_prijemce",
      "nazev_prijemce_v_puvodnim_jazyce",
      "kod_statu_sidla_prijemce",
      "vyse_podpory"
    )
  )
  p <- ag_read(
    b$czp,
    c(
      "kod_projektu",
      "poskytovatel",
      "datum_zahajeni",
      "statni_podpora_na_dobu_reseni",
      "odkaz_na_isvavai.cz",
      "hlavni_vedni_obor_oecd",
      "posledni_stav_projektu",
      "nazev_organizace",
      "ico"
    )
  )
  u <- ag_read(
    b$czo,
    c(
      "poradi",
      "kod_projektu",
      "poskytovatel",
      "ucastnik",
      "ico",
      "nazev_ucastnika",
      "zeme_sidla",
      "statni_podpora_pro_ucastnika_na_dobu_reseni",
      "ROR"
    )
  )
  status <- a |>
    filter(
      poskytovatel == "MZ0",
      druh_podpory_kod == "VOZV",
      as.integer(rok) >= ag_year(end) - 5L,
      as.integer(rok) <= ag_year(end),
      stav_podpory %in% c("PRI", "CER-1")
    )
  check_unique(status, c("identifikacni_kod_prijemce", "rok", "stav_podpory"))
  stopif(
    any(status$kod_statu_sidla_prijemce != "CZ"),
    "Review health ministry recipient countries."
  )
  d <- ag_base(
    "CZ",
    if_else(status$stav_podpory == "PRI", "CZ_CORE", "CZ_USED"),
    status$identifikacni_kod_prijemce,
    status$rok,
    ag_num(status$vyse_podpory, "CEA"),
    status$nazev_prijemce_v_puvodnim_jazyce,
    status$identifikacni_kod_prijemce
  ) |>
    mutate(status = status$stav_podpory, programme = "VOZV")
  starts <- p |> filter(ym(datum_zahajeni) %in% ag_window(end), poskytovatel == "MZ0")
  check_unique(starts, "kod_projektu")
  g <- ag_base(
    "CZ",
    "CZ_MZ",
    starts$kod_projektu,
    ym(starts$datum_zahajeni),
    ag_num(starts$statni_podpora_na_dobu_reseni, "CEP"),
    starts$nazev_organizace,
    starts$ico,
    starts[["odkaz_na_isvavai.cz"]]
  ) |>
    mutate(
      event = starts$datum_zahajeni,
      scope = starts$hlavni_vedni_obor_oecd,
      status = starts$posledni_stav_projektu
    )
  shares <- u |>
    filter(kod_projektu %in% g$reference) |>
    transmute(
      row = poradi,
      reference = kod_projektu,
      country = zeme_sidla,
      recipient = ucastnik,
      ico,
      institution = nazev_ucastnika,
      amount = ag_num(statni_podpora_pro_ucastnika_na_dobu_reseni, "CEP recipient"),
      ror = ROR
    )
  check_unique(shares, "row")
  control <- shares |> group_by(reference) |> summarise(check = sum(amount), .groups = "drop")
  stopif(
    !setequal(control$reference, g$reference) ||
      any(abs(control$check[match(g$reference, control$reference)] - g$amount) > .015),
    "Czech participant shares do not tie to approved project totals."
  )
  check <- tibble(
    country = "CZ",
    group = c("CEA PRI and CER-1", "CEP MZ0 projects", "CEP participants"),
    published = c(nrow(a), nrow(p), nrow(u)),
    screen = c(nrow(status), nrow(g), nrow(shares)),
    excluded = NA_integer_,
    note = c(
      "Development support by institute and status.",
      "State support over the life of each project.",
      "All shares, including non-Czech partners. Never added back to projects."
    )
  )
  ff <- imap_dfr(
    c(czb = 1, czp = 2, czo = 3),
    ~ ag_file("CZ", .y, paste0(cz_endpoint, cz_routes[.y]), b[[.y]], check$published[.x])
  )
  list(data = bind_rows(d, g), files = ff, audit = check, cz_shares = shares)
}

# Denmark | Statistics Denmark ---------------------------------------------

dk_off <- "https://api.statbank.dk/v1/data/FOUOFF09/JSONSTAT?lang=en&SEKTOR=1000,1100,1200&VIDOMR=30&FINANSKILDE=*&Tid=*"
dk_cap <- "https://api.statbank.dk/v1/data/FOUOFF07/JSONSTAT?lang=en&FAGET=600,640&DRIFT1=210,220&Tid=*"
dk_budget <- "https://api.statbank.dk/v1/data/FOUBUD1/JSONSTAT?lang=en&FORSKFORMAAL=070,143&SEKTOR=*&BEVILLING1=1&Tid=*"
dk_parse <- function(b, end, day) {
  z <- px_load(b$external, day, c("SEKTOR", "VIDOMR", "FINANSKILDE", "ContentsCode", "Tid"))
  y <- px_load(b$capital, day, c("FAGET", "DRIFT1", "ContentsCode", "Tid"))
  x <- px_load(b$budget, day, c("FORSKFORMAAL", "SEKTOR", "BEVILLING1", "ContentsCode", "Tid"))
  base <- function(k, code) {
    decode(k, FALSE)$dataset$dimension$ContentsCode$category$unit[[code]]$base
  }
  ty <- decode(b$capital, FALSE)$dataset$dimension$DRIFT1$category$label
  stopif(
    !identical(base(b$external, "FOUOFF09"), "m DKK") ||
      !identical(base(b$budget, "FOUBUD1"), "m DKK") ||
      !all(grepl("m DKK", unlist(ty))) ||
      !all(z$VIDOMR == "30") ||
      !all(x$BEVILLING1 == "1") ||
      !all(y$FAGET %in% c("600", "640")),
    "Review Danish series units"
  )
  annual <- z |>
    filter(
      SEKTOR == "1000",
      FINANSKILDE %in% c("8100", "8200", "8300"),
      as.integer(Tid) >= 2016,
      Tid < substr(end, 1, 4)
    )
  stopif(
    any(table(annual$Tid) != 3) || anyNA(annual$value),
    "Missing source in Danish public research financing"
  )
  first <- ag_base("DK", "DK_MED", annual$FINANSKILDE, annual$Tid, annual$value * 1e6) |>
    mutate(
      scope = "Medical and health sciences",
      programme = unname(unlist(
        decode(b$external, FALSE)$dataset$dimension$FINANSKILDE$category$label
      )[annual$FINANSKILDE]),
      status = annual$updated
    )
  invest <- y |>
    filter(FAGET == "600", DRIFT1 == "210", as.integer(Tid) >= 2016, Tid < substr(end, 1, 4))
  second <- ag_base("DK", "DK_CAP", invest$FAGET, invest$Tid, invest$value * 1e6) |>
    mutate(scope = "Health R&D capital", status = invest$updated)
  budget <- x |> filter(FORSKFORMAAL == "070", as.integer(Tid) >= 2016, Tid <= substr(end, 1, 4))
  third <- ag_base("DK", "DK_BUD", budget$SEKTOR, budget$Tid, budget$value * 1e6) |>
    mutate(
      scope = "Preventing and combating disease",
      programme = unname(unlist(decode(b$budget, FALSE)$dataset$dimension$SEKTOR$category$label)[
        budget$SEKTOR
      ]),
      status = budget$updated
    )
  tab <- function(d) {
    d |> filter(as.integer(Tid) >= 2016) |> mutate(dkk = value * 1e6) |> select(-value)
  }
  list(
    data = bind_rows(first, second, third),
    dk_tables = bind_rows(tab(z), tab(y), tab(x)),
    files = bind_rows(
      ag_file("DK", "FOUOFF09", dk_off, b$external, nrow(z)),
      ag_file("DK", "FOUOFF07", dk_cap, b$capital, nrow(y)),
      ag_file("DK", "FOUBUD1", dk_budget, b$budget, nrow(x))
    ),
    audit = tibble(
      country = "DK",
      group = c("FOUOFF09", "FOUOFF07", "FOUBUD1"),
      published = c(nrow(z), nrow(y), nrow(x)),
      screen = c(nrow(first), nrow(second), nrow(third)),
      excluded = NA_integer_,
      note = c(
        "Health, all sectors in the public research survey. External research boards, other government and other public.",
        "Medical and health capital. All funding sources.",
        "Central government appropriation sectors, disease objective 070."
      )
    )
  )
}

# Estonia | ETAG -----------------------------------------------------------

ee_link <- "https://etag.ee/en/research-info/statistics/competition-based-research-grants/"
ee_raw <- function(asof) {
  b <- agn_fetch(asof, "EE_index", ee_link)
  links <- xml_attr(xml_find_all(read_html(b), "//a[@href]"), "href")
  dx <- unique(links[
    startsWith(links, "https://etag.ee/") &
      str_detect(links, regex("decisions.*20[0-9]{2}.*[.]xlsx$", ignore_case = TRUE))
  ])
  year <- str_match(dx, "decisions.*(20[0-9]{2}).*[.]xlsx$")[, 2]
  stopif(
    length(dx) < 2 || anyNA(year) || anyDuplicated(year) > 0,
    "Review Estonian council decision workbooks"
  )
  files <- setNames(dx, year)
  list(index = b, urls = files, pages = imap(files, ~ agn_fetch(asof, paste0("EE_", .y), .x)))
}

ee_parse <- function(b, end, day) {
  zz <- imap(b$pages, function(bytes, k) {
    f <- tempfile(fileext = ".xlsx")
    on.exit(unlink(f))
    writeBin(bytes, f)
    tabs <- readxl::excel_sheets(f)
    tab <- tabs[startsWith(tabs, "Table 8")]
    stopif(length(tab) != 1L, "Review Estonian R&D institution table number")
    v <- as.matrix(suppressMessages(readxl::read_excel(
      f,
      sheet = tab,
      col_types = "text",
      col_names = FALSE,
      .name_repair = "minimal",
      range = "A1:J100"
    )))
    i <- which(v[, 1] == "R&D institution")
    j <- which(v[, 1] == "Total")
    yr <- as.character(as.integer(k) + 1L)
    stopif(
      length(i) != 1L ||
        length(j) != 1L ||
        !grepl(paste0("granted for ", yr), v[i - 1, 1], fixed = TRUE) ||
        !startsWith(v[i + 1, 9], "Granted"),
      "Check Estonian annual amount column."
    )
    q <- (i + 2L):(j - 1L)
    amt <- num_strict(str_remove_all(v[q, 9], "[[:space:]]"), "ETAG award")
    total <- as.numeric(v[j, 9])
    stopif(
      anyNA(v[q, 1]) || !is.finite(total) || abs(sum(amt, na.rm = TRUE) - total) > .01,
      "ETAG country total mismatch"
    )
    g <- ag_base("EE", "EE_ETAG", v[q, 1], yr, amt, v[q, 1], link = b$urls[[k]]) |>
      mutate(programme = paste("Call", k))
    list(
      data = g,
      file = ag_file("EE", paste0("ETAG_", k), b$urls[[k]], bytes, length(q)),
      check = total
    )
  })
  g <- map_dfr(zz, "data")
  list(
    data = g,
    files = bind_rows(
      ag_file("EE", "ETAG_index", ee_link, b$index, length(zz)),
      map_dfr(zz, "file")
    ),
    audit = tibble(
      country = "EE",
      group = "ETAG decisions",
      published = nrow(g),
      screen = sum(is.finite(g$amount)),
      excluded = sum(is.na(g$amount)),
      note = "Funding for the specified year from new calls only. Unreported institution values remain blank. Award totals verified."
    )
  )
}

# Finland | Vipunen --------------------------------------------------------

fi_link <- "https://api.vipunen.fi/api/resources/yo_talous2/data?limit=1000000"
fi_info <- "https://vipunen.fi/en-gb/"
fi_parse <- function(b, end, day) {
  # The official plan of accounts is in Finnish even in fields suffixed En.
  x <- decode(b)
  stopif(
    nrow(x) >= 1e6 || any(x$tietojoukkoPaivitettyPvm > day, na.rm = TRUE),
    "Check Vipunen row limit and publication date."
  )
  a <- x |>
    filter(
      konserni == "Ei",
      kooditAineisto == "L",
      tiliTaso0Fi == "Tuloslaskelma",
      tiliTaso5Fi == "Suomen Akatemia avustustuotot",
      statisticalYear < ag_year(end)
    )
  check_unique(a, c("statisticalYear", "kooditYliopisto"))
  g <- ag_base(
    "FI",
    "FI_RCF",
    a$kooditYliopisto,
    a$statisticalYear,
    ag_num(a$arvo, "Vipunen"),
    a$university,
    a$kooditYliopisto
  ) |>
    mutate(scope = a$tiliTaso5Fi, status = a$tietojoukkoPaivitettyPvm)
  list(
    data = g,
    files = ag_file("FI", "Vipunen", fi_link, b, nrow(x)),
    audit = tibble(
      country = "FI",
      group = "Academy income",
      published = nrow(x),
      screen = nrow(g),
      excluded = NA_integer_,
      note = "Final standalone accounts. Research Council of Finland income at universities, all disciplines."
    )
  )
}

# Greece | EKT -------------------------------------------------------------

gr_info <- "https://metrics.ekt.gr/en/gbard"
el_parse <- function(b, end, day) {
  z <- read_html(b, encoding = "UTF-8")
  v <- xml_find_all(z, "//div[contains(@class,'axes-inpage-box')]")
  captions <- str_squish(xml_text(v))
  ord <- which(str_detect(captions, "institutional funding of R&D from the ordinary budget"))
  inv <- which(str_detect(captions, "from the Public Investment Program for R&D"))
  stopif(length(ord) != 1L || length(inv) != 1L, "Check the two EKT budget components.")
  index <- c(ord, inv)
  amt <- str_match(captions[index], "^([0-9.,]+) M€")[, 2]
  year <- str_extract(captions[index], "20[0-9]{2}")
  stopif(
    anyNA(year) || n_distinct(year) != 1L || any(year > substr(day, 1, 4)),
    "Review the EKT release vintage."
  )
  g <- ag_base(
    "EL",
    c("EL_ORD", "EL_PIP"),
    c("Ordinary", "Investment"),
    year,
    ag_num(sub(",", ".", amt, fixed = TRUE), "EKT") * 1e6,
    link = gr_info
  ) |>
    mutate(status = "Preliminary", scope = captions[index])
  list(
    data = g,
    files = ag_file("EL", "EKT", gr_info, b, length(v)),
    audit = tibble(
      country = "EL",
      group = "EKT",
      published = length(v),
      screen = nrow(g),
      excluded = NA_integer_,
      note = "Two separately labelled boxes only. Page headline and prose totals differ. Do not sum. Funding series break in 2023."
    )
  )
}

# Hungary | NKFIH ----------------------------------------------------------

hu_info <- "https://nkfih.gov.hu/palyazoknak/tamogatott-projektek"
hu_raw <- function(asof) {
  b <- agn_fetch(asof, "HU", hu_info)
  opts <- xml_attr(
    xml_find_all(read_html(b, encoding = "UTF-8"), "//select[@name='azonosito']/option"),
    "value"
  )
  ids <- sort(unique(grep("^(ADVANCED|STARTING|EXCELLENCE)_[0-9]{2}$", opts, value = TRUE)))
  stopif(
    !all(c("ADVANCED_24", "EXCELLENCE_25", "STARTING_25") %in% ids),
    "Check Hungarian NKKP call codes"
  )
  urls <- setNames(paste0(hu_info, "?save=1&azonosito=", ids), ids)
  list(meta = b, urls = urls, pages = imap(urls, ~ agn_fetch(asof, paste0("HU_", .y), .x)))
}

hu_parse <- function(b, end, day) {
  r <- imap(b$pages, function(bytes, k) {
    h <- read_html(bytes, encoding = "UTF-8")
    total <- str_squish(xml_text(xml_find_first(h, "//div[@class='count-text']/..")))
    n <- as.integer(str_extract(total, "^[0-9]+"))
    cells <- xml_find_all(h, "//*[@id='palyazatok-table-desktop']//div[@class='comp-list-text']")
    stopif(is.na(n) || length(cells) != n * 8L, "Check the Hungarian result count for ", k)
    file <- ag_file("HU", k, b$urls[[k]], bytes, n)
    if (!n) {
      return(list(file = file))
    }
    m <- matrix(str_squish(xml_text(cells)), ncol = 8, byrow = TRUE)
    stopif(
      !all(m[, 1] == k) || !all(grepl("Ft", xml_text(h), fixed = TRUE)),
      "Check Hungarian grants and units"
    )
    date <- as.Date(m[, 8], "%Y.%m.%d.")
    stopif(anyNA(date) || any(date > day), "Check dates in NKKP")
    g <- ag_base(
      "HU",
      "HU_NKKP",
      paste(k, m[, 2], sep = "/"),
      paste0("20", str_sub(k, -2)),
      ag_num(str_remove_all(m[, 6], "[[:space:]]"), k),
      link = b$urls[[k]]
    ) |>
      mutate(currency = "HUF", event = as.character(date), programme = k)
    list(data = g, file = file)
  })
  g <- map_dfr(r, "data")
  check_unique(g, "reference")
  ff <- map_dfr(r, "file")
  list(
    data = g,
    files = bind_rows(ag_file("HU", "NKFIH", hu_info, b$meta, length(b$pages)), ff),
    audit = tibble(
      country = "HU",
      group = ff$file,
      published = ff$rows,
      screen = ff$rows,
      excluded = 0L,
      note = "All fields. NKKP STARTING, ADVANCED and EXCELLENCE by call year. Use awarded HUF, not total project cost."
    )
  )
}

# Ireland | Research Ireland -----------------------------------------------

ie_link <- "https://data.gov.ie/api/3/action/package_show?id=research-ireland-grant-commitments"
ie_info <- "https://data.gov.ie/dataset/research-ireland-grant-commitments"
ie_raw <- function(asof) {
  meta <- agn_fetch(asof, "IE_meta", ie_link)
  x <- decode(meta, FALSE)$result
  r <- keep(x$resources, ~ endsWith(tolower(.x$url), ".csv"))
  stopif(
    length(r) != 1L ||
      !grepl("^https://(media[.]|www[.])?researchireland[.]ie/", r[[1]]$url) ||
      substr(x$metadata_modified, 1, 10) > asof,
    "Check Research Ireland resource and date."
  )
  list(metadata = meta, awards = agn_fetch(asof, "IE", r[[1]]$url), url = r[[1]]$url)
}

ie_parse <- function(b, end, day) {
  keep <- c(
    "Project ID",
    "Programme Name",
    "Research Body",
    "Funder Name",
    "Actual Start Date",
    "Award Amount"
  )
  x <- ag_read(b$awards, keep, readr::locale(encoding = "windows-1252"))
  dt <- as.Date(x[["Actual Start Date"]], "%m/%d/%Y")
  check_unique(x, "Project ID")
  stopif(
    anyNA(dt) ||
      !all(x[["Funder Name"]] == "Research Ireland") ||
      !all(grepl("€", x[["Award Amount"]], fixed = TRUE)),
    "Verify Research Ireland award amount and date format."
  )
  v <- ag_num(str_remove_all(x[["Award Amount"]], "[€,[:space:]]"), "Research Ireland")
  g <- ag_base("IE", "IE_RI", x[["Project ID"]], substr(dt, 1, 4), v, x[["Research Body"]]) |>
    mutate(programme = x[["Programme Name"]], event = as.character(dt)) |>
    filter(period < substr(end, 1, 4))
  list(
    data = g,
    files = bind_rows(
      ag_file("IE", "CKAN", ie_link, b$metadata, 1L),
      ag_file("IE", "Research Ireland", b$url, b$awards, nrow(x))
    ),
    audit = tibble(
      country = "IE",
      group = "Research Ireland",
      published = nrow(x),
      screen = nrow(g),
      excluded = nrow(x) - nrow(g),
      note = "Only completed start years. Inaugural 2024 cohort is partial and never used for growth."
    )
  )
}

# Italy | MUR --------------------------------------------------------------

it_hub <- "https://www.mur.gov.it/it/aree-tematiche/universita/programmazione-e-finanziamenti/finanziamenti"
it_raw <- function(asof) {
  b <- agn_fetch(asof, "IT_index", it_hub)
  links <- xml_find_all(
    read_html(b, encoding = "UTF-8"),
    "//a[contains(@href,'decreto-ministeriale')]"
  )
  labels <- map_chr(links, ~ str_squish(xml_text(xml_parent(.x))))
  dates <- str_match(xml_attr(links, "href"), "-del-[0-9]{2}-[0-9]{2}-(20[0-9]{2})$")[, 2]
  urls <- tibble(
    url = url_absolute(xml_attr(links, "href"), it_hub),
    label = labels,
    year = dates
  ) |>
    filter(
      grepl("FFO", label, fixed = TRUE),
      grepl("Criteri di ripartizione del Fondo", label, ignore.case = TRUE),
      year >= "2025"
    ) |>
    distinct(year, url) |>
    arrange(desc(year)) |>
    slice_head(n = 2)
  stopif(
    nrow(urls) != 2L || diff(as.integer(urls$year)) != -1,
    "Review Italian FFO annual decree links."
  )
  papers <- setNames(urls$url, urls$year)
  v <- imap(papers, function(link, yr) {
    page <- agn_fetch(asof, paste0("IT_", yr), link)
    a <- xml_find_all(read_html(page, encoding = "UTF-8"), "//a[@href]")
    text <- str_squish(xml_text(a))
    q <- url_absolute(xml_attr(a, "href"), link)
    pdf <- unique(q[
      grepl("TABELLA 1 |TABELLE 1-", toupper(text)) &
        startsWith(q, "https://www.mur.gov.it/") &
        endsWith(tolower(q), ".pdf")
    ])
    stopif(length(pdf) != 1L, "Check MUR Table 1 link for ", yr)
    list(doc = page, file = agn_fetch(asof, paste0("ITpdf_", yr), pdf), pdf = pdf, link = link)
  })
  list(meta = b, docs = v)
}

it_parse <- function(b, end, day) {
  parse <- function(x, yr) {
    pages <- suppressMessages(pdftools::pdf_text(x$file))
    lines <- str_squish(unlist(strsplit(pages, "\n")))
    stopif(
      !any(grepl("VQR", lines)) || !any(grepl(paste0("PREMIALE ", yr), lines, fixed = TRUE)),
      "Check VQR column label in the Italian allocation table."
    )
    # Columns 7,8 then 9 (VQR), 10,11,12 (total premiale), bracketed by shares.
    # Some special universities have a blank first column. Totals must reconcile exactly.
    m <- str_match(lines, "^(.+?) (?:[0-9.]+ ){5,6}[0-9,]+% ((?:[0-9.]+ ){6})[0-9,]+%")
    m <- m[!is.na(m[, 1]) & str_detect(m[, 2], "^[[:alpha:]]"), , drop = FALSE]
    stopif(nrow(m) < 60L, "Review MUR PDF layout.")
    cols <- matrix(
      ag_num(str_remove_all(unlist(strsplit(trimws(m[, 3]), " ")), "[.]"), "FFO"),
      ncol = 6,
      byrow = TRUE
    )
    detail <- tibble(
      name = str_squish(m[, 2]),
      vqr = cols[, 3],
      incentive2 = cols[, 4],
      incentive3 = cols[, 5],
      premium = cols[, 6]
    )
    t <- filter(detail, name == "TOTALE A+B+C")
    v <- filter(detail, !startsWith(name, "TOTALE"))
    check_unique(v, "name")
    stopif(
      nrow(t) != 1L ||
        abs(sum(v$vqr) - t$vqr[1]) > 1 ||
        abs(sum(v$premium) - t$premium[1]) > 1 ||
        any(abs(v$vqr + v$incentive2 + v$incentive3 - v$premium) > 2),
      "Italian FFO VQR allocations do not tie to Table 1."
    )
    id <- str_remove(v$name, "[12]$")
    g <- ag_base("IT", "IT_VQR", id, yr, v$vqr, id, link = x$pdf) |>
      mutate(scope = "FFO Table 1 VQR", programme = "MUR")
    list(
      data = g,
      control = mutate(v, year = yr),
      file = bind_rows(
        ag_file("IT", paste0("FFO_", yr), x$link, x$doc, 1L),
        ag_file("IT", paste0("VQR_", yr), x$pdf, x$file, nrow(v))
      ),
      audit = tibble(
        country = "IT",
        group = paste("FFO", yr),
        published = nrow(v),
        screen = nrow(g),
        excluded = 0L,
        note = "Table 1 col 9. Research quality component. Institution amounts reconcile to A+B+C. Includes all disciplines."
      )
    )
  }
  tmp <- imap(b$docs, parse)
  list(
    data = map_dfr(tmp, "data"),
    files = bind_rows(ag_file("IT", "MUR", it_hub, b$meta, length(tmp)), map_dfr(tmp, "file")),
    audit = map_dfr(tmp, "audit"),
    it_check = map_dfr(tmp, "control")
  )
}

# Latvia | CSB -------------------------------------------------------------

lv_api <- "https://data.stat.gov.lv/api/v1/en/OSP_PUB/IZG/ZP/ZPR/ZPR070"
lv_info <- "https://data.stat.gov.lv/pxweb/en/OSP_PUB/START__IZG__ZP__ZPR/ZPR070/"
lv_raw <- function(asof) {
  b <- agn_fetch(asof, "LV_fields", lv_api)
  sel <- list(
    list(code = "SECTOR", selection = list(filter = "all", values = list("*"))),
    list(code = "NABS", selection = list(filter = "item", values = list("NABS07"))),
    list(code = "TIME", selection = list(filter = "all", values = list("*")))
  )
  r <- fetch(
    paste0("states/", asof, "/LV_V1"),
    lv_api,
    post = list(query = sel, response = list(format = "json-stat"))
  )
  list(meta = b, data = r)
}

lv_parse <- function(b, end, day) {
  z <- px_load(b$data, day, c("SECTOR", "NABS", "TIME"))
  m <- decode(b$meta, FALSE)$variables
  stopif(
    !all(z$NABS == "NABS07") ||
      !all(c("TOTAL", "BES", "GOV", "HES") %in% z$SECTOR) ||
      !grepl("million euro", m[[3]]$valueTexts[[1]], fixed = TRUE),
    "Check Latvian health objective and units"
  )
  r <- z |>
    select(TIME, SECTOR, value) |>
    pivot_wider(names_from = SECTOR, values_from = value) |>
    mutate(gap = TOTAL - (BES + GOV + HES))
  stopif(
    any(abs(r$gap) > .0201, na.rm = TRUE),
    "Latvia performer figures do not reconcile within rounding."
  )
  v <- z |>
    filter(
      SECTOR %in% c("GOV", "HES"),
      TIME < substr(end, 1, 4),
      TIME %in% r$TIME[is.finite(r$gap)]
    )
  g <- ag_base(
    "LV",
    "LV_HLTH",
    v$SECTOR,
    v$TIME,
    v$value * 1e6,
    if_else(v$SECTOR == "HES", "Higher education", "Government")
  ) |>
    mutate(scope = "Health budget by sector of performance", programme = v$NABS, status = v$updated)
  list(
    data = g,
    files = bind_rows(
      ag_file("LV", "ZPR070_fields", lv_api, b$meta, length(m)),
      ag_file("LV", "ZPR070", lv_api, b$data, nrow(z))
    ),
    audit = tibble(
      country = "LV",
      group = "ZPR070",
      published = nrow(z),
      screen = nrow(g),
      excluded = sum(is.na(z$value)),
      note = "NABS07. Sum HES and GOV only in years with all three performer sectors. Same budget scope as the EU source."
    ),
    lv_check = r
  )
}

# Lithuania | LMT ----------------------------------------------------------

lt_info <- "https://lmt.lrv.lt/lt/administracine-informacija/biudzeto-vykdymo-ataskaitu-rinkiniai/"
lt_raw <- function(day) {
  b <- agn_fetch(day, "LT_index", lt_info)
  a <- ag_index(b, lt_info) |>
    filter(
      str_detect(label, "Lietuvos mokslo tarybos 20[0-9]{2} m[.] (I|II|III|IV) ketvirčio"),
      endsWith(tolower(url), ".pdf")
    ) |>
    mutate(
      year = str_extract(label, "20[0-9]{2}"),
      quarter = match(str_match(label, "m[.] ([IV]+) ketvirčio")[, 2], c("I", "II", "III", "IV")),
      key = paste0(year, "Q", quarter),
      url = url_absolute(url, lt_info)
    ) |>
    arrange(desc(key))
  stopif(
    nrow(a) < 5 || !all(startsWith(a$url, "https://lmt.lrv.lt/")),
    "Review Lithuanian reporting dates."
  )
  select <- a |> filter(quarter == a$quarter[1]) |> slice_head(n = 2)
  check_unique(select, "key")
  stopif(
    nrow(select) < 2 || diff(as.integer(select$year)) != -1L,
    "Need like-for-like quarters of Lithuanian reports."
  )
  urls <- setNames(select$url, select$key)
  list(index = b, urls = urls, pages = imap(urls, ~ agn_fetch(day, paste0("LT_", .y), .x)))
}

lt_parse <- function(b, end, day) {
  a <- imap(b$pages, function(bytes, k) {
    v <- suppressMessages(pdftools::pdf_text(bytes))
    h <- str_squish(toupper(paste(head(v, 2), collapse = " ")))
    stopif(
      !str_detect(h, "LIETUVOS MOKSLO TARYB") ||
        !str_detect(h, substr(k, 1, 4)) ||
        !str_detect(h, "EUR"),
      "Check Research Council account and units."
    )
    t <- str_squish(unlist(strsplit(v, "\n")))
    q <- str_match(t, "^2[+]3 IŠLAIDOS IŠ VISO [0-9]+ (.+)$")[, 2]
    row <- head(na.omit(q), 1)
    stopif(!length(row), "Consolidated Lithuanian expenditure line is missing")
    fields <- str_extract_all(row, "[0-9][0-9 ]*,[0-9]{2}")[[1]]
    x <- ag_num(gsub(",", ".", gsub(" ", "", fields, fixed = TRUE), fixed = TRUE), "LMT")
    stopif(
      length(x) != 4 || !all(x > 0) || x[4] > x[3] + 1 || x[3] > x[2] + 1 || x[2] > x[1] + 1,
      "Review the plan, receipts and utilised amount for ",
      k
    )
    g <- ag_base(
      "LT",
      "LT_LMT",
      "LMT",
      k,
      x[4],
      "Research Council of Lithuania",
      link = b$urls[[k]]
    ) |>
      mutate(status = "Year to date", programme = "Budget execution")
    list(
      data = g,
      file = ag_file("LT", k, b$urls[[k]], bytes, length(v)),
      check = tibble(period = k, year_plan = x[1], period_plan = x[2], received = x[3], used = x[4])
    )
  })
  list(
    data = map_dfr(a, "data"),
    files = bind_rows(
      ag_file("LT", "LMT reports", lt_info, b$index, length(a)),
      map_dfr(a, "file")
    ),
    audit = tibble(
      country = "LT",
      group = "LMT accounts",
      published = length(a),
      screen = length(a),
      excluded = NA_integer_,
      note = "First consolidated 2+3 expenditure total, final used column. Includes administration. Same year-to-date months."
    ),
    lt_accounts = map_dfr(a, "check")
  )
}

# Luxembourg | FNR ---------------------------------------------------------

lu_api <- "https://www.fnr.lu/wp-json/wp/v2/search?search=CORE%20results&per_page=50"
lu_raw <- function(day) {
  b <- agn_fetch(day, "LU_index", lu_api)
  a <- decode(b) |>
    as_tibble() |>
    filter(
      str_detect(
        title,
        regex("Results.*20[0-9]{2} CORE Call|CORE 20[0-9]{2}.*Results", ignore_case = TRUE)
      ),
      startsWith(url, "https://www.fnr.lu/")
    ) |>
    mutate(
      year = str_extract(title, "20[0-9]{2}"),
      provisional = str_detect(title, regex("prelimin", ignore_case = TRUE))
    ) |>
    arrange(desc(year), provisional) |>
    distinct(year, .keep_all = TRUE) |>
    slice_head(n = 3L)
  stopif(nrow(a) < 2, "Review FNR CORE announcement links.")
  urls <- setNames(a$url, a$year)
  list(index = b, pages = imap(urls, ~ agn_fetch(day, paste0("LU_", .y), .x)), urls = urls)
}

lu_parse <- function(b, end, day) {
  a <- imap(b$pages, function(bytes, k) {
    z <- read_html(bytes, encoding = "UTF-8")
    t <- str_squish(xml_text(xml_find_first(z, "//h1")))
    p <- str_squish(xml_text(xml_find_all(z, "//*[contains(@class,'wp-block-heading')]")))
    short <- p[str_detect(p, "commitment of [0-9.]+ MEUR")]
    stopif(
      length(short) != 1L || !str_detect(t, k) || !str_detect(t, "CORE"),
      "Check FNR CORE award units or titles."
    )
    st <- if (str_detect(t, regex("preliminary", ignore_case = TRUE))) {
      "Preliminary"
    } else if (str_detect(short, regex("final results", ignore_case = TRUE))) {
      "Final"
    } else {
      "Reported"
    }
    eur <- ag_num(str_match(short, "commitment of ([0-9.]+) MEUR")[, 2], "FNR") * 1e6
    g <- ag_base(
      "LU",
      if (st == "Preliminary") "LU_PRE" else "LU_CORE",
      "CORE",
      k,
      eur,
      link = b$urls[[k]]
    ) |>
      mutate(status = st, programme = "CORE")
    list(data = g, file = ag_file("LU", paste0("CORE_", k), b$urls[[k]], bytes, 1))
  })
  list(
    data = map_dfr(a, "data"),
    files = bind_rows(ag_file("LU", "FNR index", lu_api, b$index, length(a)), map_dfr(a, "file")),
    audit = tibble(
      country = "LU",
      group = "FNR",
      published = length(a),
      screen = length(a),
      excluded = NA_integer_,
      note = "CORE lead commitment in MEUR. Preliminary call stored separately. Require two final call releases for growth."
    )
  )
}

# Malta | NSO --------------------------------------------------------------

mt_info <- "https://nso.gov.mt/research_and_development/"
mt_raw <- function(day) {
  meta <- agn_fetch(day, "MT_index", mt_info)
  a <- ag_index(meta, mt_info) |>
    filter(str_detect(url, "^https://nso.gov.mt/research-development-in-malta-20[0-9]{2}/$")) |>
    mutate(year = str_extract(url, "20[0-9]{2}")) |>
    arrange(desc(year))
  stopif(!nrow(a), "Review NSO Malta R&D release URLs")
  release <- a$url[1]
  b <- agn_fetch(day, "MT_release", release)
  links <- ag_index(b, release) |>
    filter(
      startsWith(url, "https://nso.gov.mt/"),
      endsWith(tolower(url), ".xlsx"),
      str_detect(label, "^Table [34][.]")
    ) |>
    mutate(tbl = substr(label, 7, 7))
  stopif(nrow(links) != 2 || !setequal(links$tbl, c("3", "4")), "NSO Malta tables changed")
  urls <- setNames(links$url, links$tbl)
  list(
    meta = meta,
    release = release,
    body = b,
    urls = urls,
    pages = imap(urls, ~ agn_fetch(day, paste0("MT_", .y), .x))
  )
}

mt_parse <- function(b, end, day) {
  v <- read_annex(b$pages[["3"]])
  w <- read_annex(b$pages[["4"]])
  stopif(
    !any(grepl("€000", v, fixed = TRUE)) ||
      !any(grepl("€000", w, fixed = TRUE)) ||
      !identical(unname(v[which(v[, 2] == "GOV"), 2:5]), c("GOV", "BES", "HES", "Total")) ||
      !any(grepl("Medical", w[, 5], ignore.case = TRUE)),
    "Check Maltese table labels or units"
  )
  i <- which(str_to_lower(v[, 1]) == "instruments and equipment")
  yy <- which(str_detect(v[, 1], "^20[0-9]{2}$"))
  stopif(
    !length(i) || length(i) != length(yy) || any(i <= yy),
    "NSO equipment table layout changed"
  )
  q <- tibble(
    period = v[yy, 1],
    gov = ag_num(v[i, 2], "GOV"),
    bes = ag_num(v[i, 3], "BES"),
    hes = ag_num(v[i, 4], "HES"),
    total = ag_num(v[i, 5], "ALL")
  )
  stopif(any(abs(q$total - q$bes - q$hes - q$gov) > .015), "Malta instrument sectors do not tie")
  codes <- w[, 1]
  codes[!codes %in% c("GOV", "HES", "BES", "Total")] <- NA_character_
  fields <- tibble(sector = codes, period = w[, 2], medical = w[, 5]) |>
    fill(sector) |>
    filter(sector %in% c("GOV", "HES"), period %in% q$period) |>
    mutate(amount = ag_num(medical, "Medical") * 1000)
  check_unique(fields, c("sector", "period"))
  stopif(nrow(fields) != 2 * nrow(q), "Missing Maltese medical field")
  assets <- q |>
    select(period, GOV = gov, HES = hes) |>
    pivot_longer(-period, names_to = "sector", values_to = "amt")
  da <- ag_base(
    "MT",
    "MT_EQUIP",
    assets$sector,
    assets$period,
    assets$amt * 1000,
    assets$sector,
    link = b$urls[["3"]]
  )
  dm <- ag_base(
    "MT",
    "MT_MED",
    fields$sector,
    fields$period,
    fields$amount,
    fields$sector,
    link = b$urls[["4"]]
  )
  list(
    data = bind_rows(da, dm),
    files = bind_rows(
      ag_file("MT", "NSO index", mt_info, b$meta, 1),
      ag_file("MT", "NSO release", b$release, b$body, 1),
      ag_file("MT", "Table 3", b$urls[["3"]], b$pages[["3"]], nrow(v)),
      ag_file("MT", "Table 4", b$urls[["4"]], b$pages[["4"]], nrow(w))
    ),
    audit = tibble(
      country = "MT",
      group = "NSO",
      published = nrow(v) + nrow(w),
      screen = nrow(da) + nrow(dm),
      excluded = NA_integer_,
      note = "Higher education and government, all sources. Tables 3 and 4 in thousands of euros. May overlap Eurostat."
    )
  )
}

# Netherlands | NWO --------------------------------------------------------

nl_link <- "https://nwopen-api.nwo.nl/NWOpen-API/api/Projects"
nl_info <- "https://doi.org/10.5281/zenodo.14918287"
nl_raw <- function(asof) {
  yr <- as.integer(substr(asof, 1, 4))
  map(setNames((yr - 3L):yr, (yr - 3L):yr), function(y) {
    page <- function(i) {
      url <- sprintf("%s?reporting_year=%d&per_page=250&page=%d", nl_link, y, i)
      agn_fetch(asof, paste0("NL_", y, "_", i), url)
    }
    b <- page(1L)
    m <- decode(b, FALSE)$meta
    stopif(is.null(m$count) || is.null(m$pages) || m$pages > 75, "NWO API pagination has changed")
    if (m$pages < 2) {
      return(list(b))
    }
    c(list(b), map(2:m$pages, page))
  })
}

nl_parse <- function(b, end, day) {
  all <- imap(b, function(chunk, yr) {
    docs <- map(chunk, decode)
    m <- map_dfr(docs, function(q) {
      as_tibble(q$meta[c("count", "per_page", "pages", "page", "date")])
    })
    stopif(
      !identical(as.integer(m$page), seq_along(docs)) ||
        length(unique(m$count)) != 1L ||
        any(substr(m$date, 1, 10) > day) ||
        any(m$pages != max(1, nrow(m))),
      "Check NWO pages and dates"
    )
    files <- imap_dfr(
      chunk,
      ~ ag_file(
        "NL",
        paste0("NWO_", yr, "_", .y),
        sprintf("%s?reporting_year=%s&per_page=250&page=%d", nl_link, yr, .y),
        .x,
        length(docs[[.y]]$projects$project_id)
      )
    )
    z <- map_dfr(docs, function(q) {
      if (!length(q$projects)) {
        return(tibble())
      }
      p <- q$projects
      host <- map_chr(p$project_members, function(a) {
        if (!is.data.frame(a)) {
          return(NA_character_)
        }
        u <- unique(clean(a$organisation[a$role == "Main Applicant"]))
        if (length(u) == 1 && nzchar(u)) u else NA_character_
      })
      ag_base(
        "NL",
        "NL_NWO",
        p$project_id,
        p$reporting_year,
        p$award_amount,
        host,
        link = na_if(p$grant_id, "")
      ) |>
        mutate(
          event = substr(p$start_date, 1, 10),
          programme = p$funding_scheme,
          scope = p$department
        )
    })
    stopif(
      nrow(z) != m$count[1] || (nrow(z) > 0 && any(z$period != yr)),
      "NWO project count or reporting year mismatch."
    )
    list(data = z, files = files)
  })
  d <- map_dfr(all, "data")
  check_unique(d, "reference")
  stopif(any(d$amount <= 0, na.rm = TRUE), "Unexpected nonpositive NWO amount")
  audit <- d |>
    group_by(period) |>
    summarise(
      country = "NL",
      group = paste("NWO", first(period)),
      published = n(),
      screen = sum(is.finite(amount)),
      excluded = sum(is.na(amount)),
      note = "Unreported values excluded. Reporting year only. Host is the main applicant affiliation, not a share.",
      .groups = "drop"
    ) |>
    select(-period)
  list(data = d, files = map_dfr(all, "files"), audit = audit)
}

# Poland | NCN -------------------------------------------------------------

# RAD-on's public POL-on project feed is cursor-paginated (at most 100 records).
# Keep only non-personal fields in the page cache. No raw applicant or investigator data.
pl_url <- "https://radon.nauka.gov.pl/opendata/polon/projects"
pl_info <- "https://radon.nauka.gov.pl/dane/projekty"
pl_ncn <- "f1244717-78c4-45d5-889f-ea59691bd4ba"
pl_packet <- function(b) {
  d <- decode(b, FALSE)
  stopif(
    is.null(d$pagination$maxCount) || !length(d$results) || length(d$results) > 100L,
    "Review POL-on response metadata."
  )
  ids <- map_chr(d$results, "projectUuid")
  out <- map_dfr(d$results, function(p) {
    # NZ is NCN's life sciences panel family, including agriculture.
    num <- toupper(clean(scalar(p$projectNumber, "")))
    if (!grepl("/NZ[1-9]/", num)) {
      return(NULL)
    }
    f <- keep(p$financingInstitutions, ~ identical(.x$financingInstitutionUuid, pl_ncn))
    if (!length(f)) {
      return(NULL)
    }
    lead <- keep(p$implementingInstitutions, ~ identical(.x$leader, "Tak"))
    host <- if (length(lead) == 1L) scalar(lead[[1]]$institutionName) else NA_character_
    org <- if (length(lead) == 1L) scalar(lead[[1]]$institutionUuid) else NA_character_
    map_dfr(f, function(v) {
      tibble(
        uuid = p$projectUuid,
        reference = num,
        grant = scalar(v$grantDate),
        starts = scalar(p$projectStartDate),
        ncn = scalar(v$financingInstitutionName),
        reported = as.character(scalar(v$nationalFunds)),
        host,
        org,
        providers = length(f)
      )
    })
  })
  list(
    ids = ids,
    x = out,
    expected = d$pagination$maxCount,
    cursor = scalar(d$pagination$token, ""),
    sha = hsh_raw(b)
  )
}

pl_page_run <- function(asof, first_size = 100L) {
  cursor <- ""
  n <- 0L
  pages <- list()
  seen <- character()
  for (i in 1:1200) {
    size <- if (i == 1L) first_size else 100L
    key <- paste0(
      "states/",
      asof,
      "/pl_ncn/v1_",
      if (first_size == 100L) "" else paste0("s", first_size, "_"),
      i,
      "_",
      substr(hsh_raw(charToRaw(cursor)), 1, 12)
    )
    chunk <- cache_eval(key, function() {
      query <- list(resultNumbers = as.character(size))
      if (nzchar(cursor)) {
        query$token <- cursor
      }
      pl_packet(get_bytes(pl_url, query, spacing = 1.45))
    })
    if (i == 1) {
      expected <- chunk$expected
    }
    stopif(
      chunk$expected != expected || any(chunk$ids %in% seen) || anyDuplicated(chunk$ids) > 0,
      "RAD-on moved during collection. Recheck from a fresh cache before publication."
    )
    pages[[i]] <- chunk
    n <- n + length(chunk$ids)
    if (i %% 25 == 0 || i == 1 || n == expected) {
      message("POL-on pages ", i, "   ", n, " of ", expected)
    }
    if (n >= expected || length(chunk$ids) < size || !nzchar(chunk$cursor)) {
      break
    }
    seen <- c(seen, chunk$ids)
    cursor <- chunk$cursor
    stopif(!nzchar(cursor), "Truncated POL-on cursor.")
  }
  stopif(n > expected, "POL-on count exceeded the reported total.")
  pages
}
# A single cursor stream may miss entries with identical update times at a page
# boundary. Request a shifted first page through the documented resultNumbers
# parameter only if needed. No cursors are fabricated. Reconcile the union by UUID.
pl_grab <- function(asof) {
  a <- pl_page_run(asof)
  expected <- a[[1]]$expected
  ids <- unlist(map(a, "ids"), use.names = FALSE)
  if (length(ids) < expected) {
    message(
      "POL-on yielded ",
      length(ids),
      " of ",
      expected,
      " unique projects. Checking a shifted set of page boundaries."
    )
    alt <- pl_page_run(asof, 47L)
    stopif(expected != alt[[1]]$expected, "New POL-on vintage detected during the second query")
    a <- c(a, alt)
  }
  ids <- unlist(map(a, "ids"), use.names = FALSE)
  stopif(
    n_distinct(ids) != expected,
    "POL-on unique project count disagrees after two public page sequences"
  )
  a
}

pl_parse <- function(b, end, day) {
  n <- n_distinct(unlist(map(b, "ids")))
  stopif(!length(b) || n != b[[1]]$expected, "Incomplete POL-on data")
  v <- map_dfr(b, "x") |> distinct()
  stopif(
    any(!str_detect(toupper(v$ncn), "NARODOWE CENTRUM NAUKI")) ||
      anyDuplicated(v$uuid[v$providers == 1L]) > 0L,
    "Review NCN funder or record versions"
  )
  x <- v |>
    mutate(year = substr(grant, 1, 4), pln = num_strict(reported, "PLN")) |>
    group_by(reference) |>
    summarise(
      reports = n_distinct(uuid),
      providers = max(providers),
      distinct_dates = n_distinct(year),
      distinct_amounts = n_distinct(pln),
      year = first(year),
      pln = first(pln),
      host = if (n_distinct(org) == 1) first(host) else NA_character_,
      org = if (n_distinct(org) == 1) first(org) else NA_character_,
      .groups = "drop"
    ) |>
    mutate(
      reason = case_when(
        providers != 1 ~ "Multiple provider entries",
        distinct_dates != 1 | is.na(year) ~ "Missing or conflicting grant years",
        distinct_amounts != 1 ~ "Conflicting values",
        !is.finite(pln) | pln <= 0 ~ "No positive amount",
        year >= substr(end, 1, 4) ~ "Year still open",
        year < as.character(ag_year(end) - 5L) ~ "Earlier years",
        TRUE ~ "Included"
      )
    )
  y <- filter(x, reason == "Included")
  d <- ag_base("PL", "PL_NCN", y$reference, y$year, y$pln, y$host, y$org, pl_info) |>
    mutate(scope = str_extract(reference, "NZ[1-9]"), status = "Reported", programme = "NCN")
  check_unique(d, "reference")
  list(
    data = d,
    files = imap_dfr(
      b,
      ~ tibble(
        country = "PL",
        file = paste0("RAD_", .y),
        url = pl_url,
        rows = length(.x$ids),
        sha256 = .x$sha
      )
    ),
    audit = tibble(
      country = "PL",
      group = c("RAD-on universe", "NCN references"),
      published = c(b[[1]]$expected, nrow(x)),
      screen = c(n, nrow(d)),
      excluded = c(0L, nrow(x) - nrow(d)),
      note = c(
        "Unique project UUID count verified against POL-on maxCount across pages.",
        "NZ1 to NZ9 including agriculture. Five completed grant years. One positive, unambiguous PLN amount per reference."
      )
    ),
    pl_check = x |>
      group_by(year, reason) |>
      summarise(references = n(), reports = sum(reports), .groups = "drop")
  )
}

# Portugal | FCT -----------------------------------------------------------

pt_link <- "https://www.fct.pt/sobre/a-fct-em-numeros/projetos-de-id/"
pt_raw <- function(asof) {
  b <- agn_fetch(asof, "PT_index", pt_link)
  l <- xml_attr(xml_find_all(read_html(b), "//a[@href]"), "href")
  a <- unique(l[startsWith(l, "https://www.fct.pt/") & endsWith(tolower(l), ".csv")])
  stopif(length(a) != 1, "Check the FCT project list")
  list(index = b, data = agn_fetch(asof, "PT_projects", a), url = a)
}

pt_parse <- function(b, end, day) {
  z <- strict_csv(
    b$data,
    c(
      "Data aprovação",
      "Referência FCT",
      "DOI",
      "Concurso",
      "Domínio Científico",
      "Instituição Proponente",
      "Financiamento Concedido"
    )
  )
  a <- z |>
    transmute(
      ref = .data[["Referência FCT"]],
      doi = DOI,
      approved = as.Date(.data[["Data aprovação"]], "%d/%m/%Y"),
      programme = Concurso,
      field = .data[["Domínio Científico"]],
      entity = .data[["Instituição Proponente"]],
      eur = .data[["Financiamento Concedido"]]
    )
  stopif(
    !any(a$field == "Ciências Médicas e da Saúde", na.rm = TRUE) ||
      any(a$approved > as.Date(day), na.rm = TRUE),
    "FCT field or grant date changed"
  )
  r <- a |> filter(field == "Ciências Médicas e da Saúde", approved >= "2020-01-01")
  check_unique(r, "ref")
  stopif(!all(endsWith(r$eur, "€")), "FCT currency changed")
  amt <- ag_num(sub(",", ".", str_remove_all(r$eur, "[€[:space:]]"), fixed = TRUE), "FCT approvals")
  g <- ag_base(
    "PT",
    "PT_FCT",
    r$ref,
    substr(r$approved, 1, 4),
    amt,
    r$entity,
    link = if_else(str_detect(r$doi, "^10[.]"), paste0("https://doi.org/", r$doi), NA_character_)
  ) |>
    mutate(event = as.character(r$approved), scope = r$field, programme = r$programme)
  list(
    data = g,
    files = bind_rows(
      ag_file("PT", "FCT_index", pt_link, b$index, 1L),
      ag_file("PT", "FCT", b$url, b$data, nrow(z))
    ),
    audit = tibble(
      country = "PT",
      group = "FCT health",
      published = nrow(z),
      screen = nrow(g),
      excluded = NA_integer_,
      note = paste(
        "Annual approvals by proposer. Whole project. Last approval in full list",
        max(a$approved, na.rm = TRUE)
      )
    )
  )
}

# Romania | UEFISCDI -------------------------------------------------------

ro_info <- "https://uefiscdi.gov.ro/proiecte-de-cercetare-exploratorie-pce"
ro_parse <- function(b, end, day) {
  h <- read_html(b, encoding = "UTF-8")
  tag <- clean(xml_text(xml_find_first(h, "//*[contains(@class,'instrumentTabSelected')]//a")))
  z <- xml_find_all(h, "//*[contains(@class,'instrumentIconFonduri')]")
  label <- str_squish(xml_text(z))
  stopif(
    length(z) != 1L ||
      !str_detect(tag, "^PCE20[0-9]{2}$") ||
      !grepl("Fonduri totale", label, fixed = TRUE),
    "Review the current Romanian exploratory research call"
  )
  v <- str_match(label, "([0-9.]+) RON")[, 2]
  amount <- ag_num(gsub(".", "", v, fixed = TRUE), "PCE budget")
  stopif(!is.finite(amount) || amount < 1e6, "Check PCE call budget units")
  g <- ag_base("RO", "RO_PCE", tag, substr(tag, 4L, 7L), amount, link = ro_info) |>
    mutate(currency = "RON", status = "Call envelope", programme = tag)
  list(
    data = g,
    files = ag_file("RO", "PCE", ro_info, b, 1),
    audit = tibble(
      country = "RO",
      group = "PCE",
      published = 1L,
      screen = 1L,
      excluded = NA_integer_,
      note = "Current exploratory research call. RON ceiling only, not awards or spending. No conversion using displayed EUR."
    )
  )
}

# Slovakia | APVV ----------------------------------------------------------

sk_link <- "https://www.apvv.sk/databaza-financovanych-projektov.html"
sk_find <- function(page) {
  h <- read_html(page, encoding = "UTF-8")
  opts <- xml_find_all(h, "//select[@name='project_calls[]']//option")
  med <- xml_text(xml_find_first(h, "//select[@name='science']/option[@value='3061']"))
  stopif(is.na(med) || med != "Lekárske vedy", "Check the medical field in APVV")
  tibble(call = str_squish(xml_text(opts)), id = xml_attr(opts, "value")) |>
    filter(str_detect(call, "^VV [0-9]{4}$")) |>
    mutate(year = as.integer(substr(call, 4, 7))) |>
    arrange(desc(year)) |>
    slice_head(n = 5)
}

sk_pages <- function(b) {
  h <- read_html(b, encoding = "UTF-8")
  links <- xml_attr(xml_find_all(h, "//a[contains(@href,'select_index=')]"), "href")
  max(c(0L, as.integer(str_match(links, "select_index=(\\d+)")[, 2])), na.rm = TRUE)
}

sk_raw <- function(asof) {
  b <- agn_fetch(asof, "SK_meta", sk_link)
  calls <- sk_find(b)
  stopif(nrow(calls) != 5, "Check APVV calls")
  bodies <- map(setNames(calls$id, calls$call), function(k) {
    page <- function(i) {
      url <- paste0(
        sk_link,
        "?select_index=",
        i,
        "&project_calls%5B0%5D=",
        k,
        "&science=3061&order_by=project_number-ASC"
      )
      agn_fetch(asof, paste0("SK_", k, "_", i), url)
    }
    first <- page(0L)
    n <- sk_pages(first)
    stopif(n > 25, "Check APVV pagination.")
    if (!n) {
      return(list(first))
    }
    c(list(first), map(seq_len(n), page))
  })
  list(meta = b, bodies = bodies)
}

sk_parse <- function(b, end, day) {
  calls <- sk_find(b$meta)
  res <- imap(b$bodies, function(pages, k) {
    id <- calls$id[calls$call == k]
    z <- imap(pages, function(b, j) {
      h <- read_html(b, encoding = "UTF-8")
      t <- xml_find_all(h, "//tr[count(td)=7]")
      url <- paste0(
        sk_link,
        "?select_index=",
        j - 1L,
        "&project_calls%5B0%5D=",
        id,
        "&science=3061&order_by=project_number-ASC"
      )
      file <- ag_file("SK", paste0("APVV_", id, "_", j), url, b, length(t))
      stopif(sk_pages(b) >= length(pages), "APVV has more pages than expected")
      if (!length(t)) {
        stopif(
          !grepl("neboli nájdené žiadne financované projekty", xml_text(h), fixed = TRUE) ||
            length(pages) != 1L,
          "Slovak project page missing or changed"
        )
        return(list(file = file))
      }
      get <- function(i) str_squish(xml_text(xml_find_first(t, paste0("./td[", i, "]"))))
      stopif(
        !all(get(5) == k & get(6) == "Lekárske vedy") || !all(str_detect(get(1), "^APVV-")),
        "APVV call or field filter changed"
      )
      g <- ag_base(
        "SK",
        "SK_VV",
        get(1),
        substr(get(5), 4, 7),
        ag_num(str_remove_all(get(4), "[[:space:]]"), "APVV"),
        get(3),
        link = url
      ) |>
        mutate(scope = get(6), programme = get(5))
      list(file = file, data = g)
    })
    list(data = map_dfr(z, "data"), file = map_dfr(z, "file"))
  })
  d <- map_dfr(res, "data")
  check_unique(d, "reference")
  counts <- unname(map_int(res, ~ nrow(.x$data)))
  list(
    data = d,
    files = bind_rows(
      ag_file("SK", "APVV_calls", sk_link, b$meta, nrow(calls)),
      map_dfr(res, "file")
    ),
    audit = tibble(
      country = "SK",
      group = calls$call,
      published = counts,
      screen = counts,
      excluded = 0L,
      note = if_else(
        counts == 0,
        "No published rows in this call. Never reported as zero funding.",
        "APVV medical science field. VV general call year. Release can lag the award."
      )
    )
  )
}

# Slovenia | ARIS ----------------------------------------------------------

si_api <- "https://pxweb.aris-rs.si/api/v1/en/SiRIData/01_Znanost/01_Financiranje/SiRID-0038.px"
si_download <- function(asof) {
  m <- agn_fetch(asof, "SI_meta", si_api)
  u <- decode(m, FALSE)$variables
  stopif(
    !identical(map_chr(u, "code"), c("Prejemnik", "Časovno obdobje", "Meritve")) ||
      u[[3]]$valueTexts[[1]] != "Actual Amount (EUR)",
    "SiRIData layout or unit has changed."
  )
  y <- tail(unlist(u[[2]]$values), 6)
  req <- list(
    query = list(
      list(code = "Prejemnik", selection = list(filter = "all", values = list("*"))),
      list(code = "Časovno obdobje", selection = list(filter = "item", values = as.list(y)))
    ),
    response = list(format = "json-stat")
  )
  p <- fetch(paste0("states/", asof, "/SI_38_v1"), si_api, post = req)
  list(data = p, meta = m)
}
# National releases presenting different research measures. Keep scopes and release years separate.
si_link <- "https://pxweb.aris-rs.si/pxweb/en/SiRIData/SiRIData__01_Znanost__01_Financiranje/SiRID-0038.px/"
si_parse <- function(b, end, day) {
  a <- px_load(b$data, day, c("Prejemnik", "Časovno obdobje", "Meritve"))
  labels <- decode(b$data, FALSE)$dataset$dimension
  stopif(
    !identical(unname(unlist(labels$Meritve$category$label)), "Actual Amount (EUR)"),
    "ARIS changed its units"
  )
  d <- a |>
    transmute(
      id = Prejemnik,
      year = .data[["Časovno obdobje"]],
      amount = value,
      name = unname(unlist(labels$Prejemnik$category$label)[Prejemnik]),
      updated
    )
  check_unique(d, c("id", "year"))
  verify <- d |>
    group_by(year) |>
    summarise(
      rollup = sum(amount[id != "0"], na.rm = TRUE),
      total = amount[id == "0"],
      gap = rollup - total,
      contributors = sum(id != "0" & is.finite(amount)),
      .groups = "drop"
    )
  stopif(
    nrow(verify) != 6 ||
      anyNA(verify) ||
      any(abs(verify$gap) > .02) ||
      !any(d$id == "302" & grepl("ONKOLO", d$name)) ||
      anyNA(d$name),
    "ARIS annual funding totals or recipient ID changed"
  )
  a <- d |> filter(id != "0", year < substr(end, 1, 4), is.finite(amount))
  g <- ag_base("SI", "SI_ARIS", a$id, a$year, a$amount, a$name, a$id) |>
    mutate(status = a$updated, subset = a$id == "302")
  list(
    data = g,
    files = bind_rows(
      ag_file("SI", "SiRID-0038 fields", si_api, b$meta, 3L),
      ag_file("SI", "SiRID-0038", si_api, b$data, nrow(d))
    ),
    si_totals = verify,
    audit = tibble(
      country = "SI",
      group = "ARIS",
      published = nrow(d),
      screen = nrow(g),
      excluded = sum(is.na(d$amount)),
      note = "Actual EUR. Exclusions count missing cells. Exclude total code 0 and reconcile all recipient values to it."
    )
  )
}

# Spain | ISCIII -----------------------------------------------------------

es_root <- "https://www.infosubvenciones.es/bdnstrans/api/"
es_info <- "https://www.infosubvenciones.es/bdnstrans/GE/es/concesiones"
es_calls <- paste0(
  es_root,
  "convocatorias/busqueda?page=0&pageSize=200&descripcion=ACCI%C3%93N%20ESTRAT%C3%89GICA%20EN%20SALUD"
)
es_grants <- paste0(es_root, "concesiones/busqueda")
es_roster <- function(b) {
  z <- decode(b)
  stopif(
    is.null(z$content) || nrow(z$content) != z$totalElements || z$totalPages != 1,
    "Check Spanish AES call count"
  )
  ids <- z$content |>
    filter(codigoInvente == "INV00003703") |>
    mutate(
      call = as.character(numeroConvocatoria),
      published = fechaRecepcion,
      description = descripcion,
      year = as.integer(str_match(
        str_to_lower(descripcion),
        "(?:correspondiente al año |acción estratégica en salud )(20[0-9]{2})"
      )[, 2])
    ) |>
    filter(
      year >= 2022,
      grepl(
        "subvenciones de la acción estratégica en salud",
        str_to_lower(description),
        fixed = TRUE
      )
    ) |>
    select(call, published, year, description) |>
    arrange(year)
  check_unique(ids, "year")
  check_unique(ids, "call")
  stopif(
    !all(c("609489", "682488", "734336", "801915", "876727") %in% ids$call),
    "Review ISCIII annual AES call IDs"
  )
  ids
}

es_raw <- function(asof) {
  b <- agn_fetch(asof, "ES_calls", es_calls)
  calls <- es_roster(b)
  bodies <- map(setNames(calls$call, calls$call), function(k) {
    page <- function(i) {
      url <- sprintf("%s?numeroConvocatoria=%s&page=%d&pageSize=500", es_grants, k, i)
      agn_fetch(asof, paste0("ES_", k, "_", i), url)
    }
    first <- page(0L)
    x <- decode(first, FALSE)
    stopif(
      is.null(x$totalElements) || is.null(x$totalPages) || x$totalPages > 120,
      "Check Spanish concessions API for call ",
      k
    )
    if (x$totalPages < 2L) {
      return(list(first))
    }
    c(list(first), map(seq_len(x$totalPages - 1), page))
  })
  list(meta = b, bodies = bodies)
}

es_parse <- function(b, end, day) {
  calls <- es_roster(b$meta)
  res <- imap(b$bodies, function(pages, k) {
    meta <- map(pages, decode)
    file <- imap_dfr(
      pages,
      ~ ag_file(
        "ES",
        paste0("BDNS_", k, "_", .y),
        sprintf("%s?numeroConvocatoria=%s&page=%d&pageSize=500", es_grants, k, .y - 1L),
        .x,
        meta[[.y]]$numberOfElements
      )
    )
    n <- unique(map_int(meta, "totalElements"))
    stopif(
      length(n) != 1L ||
        !identical(map_int(meta, "number"), seq_along(pages) - 1L) ||
        any(map_int(meta, "totalPages") != if (n) length(meta) else 0) ||
        n != sum(file$rows),
      "Review BDNS pagination for ",
      k
    )
    if (!n) {
      return(list(file = file, n = n))
    }
    a <- map_dfr(meta, "content")
    stopif(
      nrow(a) != n ||
        any(
          a$numeroConvocatoria != k | a$codigoInvente != "INV00003703" | a$fechaConcesion > day
        ) ||
        any(!startsWith(a$instrumento, "SUBVENCIÓN")),
      "AES call, instrument or issuer changed"
    )
    id <- str_extract(a$beneficiario, "^[ABCDEFGHJNPQRSUVW][A-Z0-9]{8}(?= )")
    name <- if_else(!is.na(id), str_squish(sub("^[^ ]+ +[- ]*", "", a$beneficiario)), NA_character_)
    z <- ag_base(
      "ES",
      "ES_AES",
      a$codConcesion,
      ym(a$fechaConcesion),
      ag_num(a$importe, "AES"),
      name,
      id,
      paste0("https://www.infosubvenciones.es/bdnstrans/GE/es/convocatoria/", k)
    ) |>
      mutate(
        programme = k,
        event = a$fechaConcesion,
        status = a$fechaAlta,
        scope = "AES annual grant call"
      )
    list(file = file, data = z, n = n)
  })
  d <- map_dfr(res, "data")
  check_unique(d, "reference")
  calls$decisions <- unname(map_int(res, "n"))
  calls$through_cut <- vapply(
    calls$call,
    function(k) sum(d$programme == k & d$period %in% ag_window(end)),
    integer(1)
  )
  stopif(
    max(calls$year) < ag_year(end) || any(calls$decisions == 0 & calls$year < ag_year(end) - 1L),
    "Review annual AES call coverage"
  )
  list(
    data = filter(d, period %in% ag_window(end)),
    files = bind_rows(
      ag_file("ES", "AES_calls", es_calls, b$meta, decode(b$meta)$totalElements),
      map_dfr(res, "file")
    ),
    es_calls = calls,
    audit = tibble(
      country = "ES",
      group = paste("AES", calls$year),
      published = calls$decisions,
      screen = calls$through_cut,
      excluded = calls$decisions - calls$through_cut,
      note = "ISCIII annual AES calls only. No decisions means pending or unreported."
    )
  )
}

# Sweden | Swecris ---------------------------------------------------------

swe_info <- "https://www.vr.se/english/swecris/swecris-api.html"
swe_api <- "https://swecris-api.vr.se/v1/"
swe_routes <- c(
  ki = "organisations/202100-2973",
  vr = "fundings/funders/202100-5208",
  forte = "fundings/funders/202100-5240",
  ki_vr = "fundings/funders/202100-5208/organisations/202100-2973",
  ki_forte = "fundings/funders/202100-5240/organisations/202100-2973"
)
sw_open <- function() {
  k <- Sys.getenv("SWECRIS_TOKEN", "")
  if (!nzchar(k)) {
    z <- rawToChar(get_bytes(swe_info))
    k <- unique(unlist(str_extract_all(z, "VRSwecrisAPI[0-9]+-[0-9]+")))
    stopif(
      length(k) != 1L,
      "Swecris test token changed. Set SWECRIS_TOKEN to a registered read token."
    )
  }
  k
}

sw_raw <- function(asof) {
  k <- NULL
  imap(swe_routes, function(route, nm) {
    message("Swecris ", nm)
    fetch_sw <- function() {
      if (is.null(k)) {
        k <<- sw_open()
      }
      api_open_read(paste0(swe_api, route), k)
    }
    cache_eval(paste0("states/", asof, "/sw_", nm), fetch_sw)
  })
}

sw_parse <- function(b, end, day) {
  ki <- decode(b$ki)
  stopif(
    ki$organisationId[1] != "202100-2973" || ki$organisationNameEn[1] != "Karolinska Institutet",
    "Check Karolinska organisation identity"
  )
  files <- ag_file("SE", "KI_lookup", paste0(swe_api, swe_routes[1]), b$ki, 1L)
  ids <- c(vr = "202100-5208", forte = "202100-5240")
  yrs <- as.character(seq(ag_year(end) - 4L, ag_year(end)))
  src <- imap(b[-1], function(bytes, nm) {
    iso <- ids[sub("ki_", "", nm)]
    x <- decode(bytes)
    require_cols(
      x,
      c(
        "fundingOrganisationId",
        "fundingAmountSek",
        "fundingStartDate",
        "fundingEndDate",
        "projectId"
      )
    )
    stopif(!all(x$fundingOrganisationId == iso), "Unexpected Swecris funder")
    distinct_x <- x |>
      distinct() |>
      transmute(
        funder = fundingOrganisationId,
        id = projectId,
        year = substr(fundingStartDate, 1, 4),
        first = as.character(fundingStartDate),
        last = as.character(fundingEndDate),
        sek = as.numeric(fundingAmountSek)
      ) |>
      filter(year %in% yrs)
    check_unique(distinct_x, c("id", "year"))
    stopif(
      !setequal(yrs, distinct_x$year) || anyNA(distinct_x$sek),
      "Swecris lacks a schedule year"
    )
    list(
      table = distinct_x,
      file = ag_file("SE", nm, paste0(swe_api, swe_routes[nm]), bytes, nrow(x)),
      audit = tibble(
        country = "SE",
        group = nm,
        published = nrow(x),
        screen = nrow(distinct_x),
        excluded = sum(duplicated(x)),
        note = "Exclusions are exact duplicates across the full response. Screen uses project-year rows in the five-year window."
      )
    )
  })
  d <- map_dfr(names(ids), function(k) {
    total <- src[[k]]$table
    subi <- src[[paste0("ki_", k)]]$table
    stopif(
      nrow(anti_join(subi, total, by = names(total))) != 0,
      "Swecris KI record unmatched to council-year amount"
    )
    own <- paste(total$id, total$year) %in% paste(subi$id, subi$year)
    ag_base(
      "SE",
      paste0("SE_", toupper(k)),
      total$id,
      total$year,
      total$sek,
      ifelse(own, "Karolinska Institutet", NA_character_),
      ifelse(own, "202100-2973", NA_character_)
    ) |>
      mutate(event = total$first, status = "Scheduled funding", programme = k, subset = own)
  })
  list(data = d, files = bind_rows(files, map_dfr(src, "file")), audit = map_dfr(src, "audit"))
}

# Forward budgets | annual editions, kept outside the rolling grants panel ----

# Each reader returns current and prior amounts in whole local currency.
# Only compare the two columns named by the publisher. Missing lines never
# turn into zero and parent totals must not be summed with their components.
forward_inputs <- function(folder = "inputs") {
  x <- input_sheet("Forward Budgets", folder) |>
    mutate(across(everything(), clean)) |>
    filter(Enabled != "" | Feed != "") |>
    rename(
      feed = Feed,
      country = Country,
      url = `Source URL`,
      second = `Second URL`,
      basis = Stage,
      prior_basis = `Prior basis`
    ) |>
    mutate(year = as.integer(FY))
  check_unique(x, "feed")
  supported <- c(
    "AT24",
    "AT31",
    "AT24B",
    "AT31B",
    "DE15",
    "DE30",
    "DK16",
    "DK19",
    "EE",
    "FI29",
    "FI33",
    "FR",
    "IE",
    "LT",
    "LU",
    "MT",
    "NL",
    "PL",
    "PT",
    "SE09",
    "SE16",
    "SI"
  )
  stopif(any(!x$feed %in% supported), "Use the existing reader IDs in Forward Budgets.")
  stopif(
    any(!x$Enabled %in% c("Yes", "No")) ||
      any(!x$Auto %in% c("Yes", "No")) ||
      anyNA(x$year) ||
      any(x$year < 2025 | x$year > 2100) ||
      any(x$country != substr(x$feed, 1, 2) | !x$country %in% names(eu27)) ||
      any(!nzchar(x$basis) | !nzchar(x$prior_basis)),
    "Review Forward Budgets. Check identifiers, switches and fiscal years."
  )
  filter(x, Enabled == "Yes")
}

# Reject changed labels or ambiguous totals instead of guessing the right row.
fb_one <- function(x, label) {
  stopif(length(x) != 1L || is.na(x) || !nzchar(x), "Expected one match for ", label)
  x
}
fb_check <- function(x, pattern) {
  stopif(!any(str_detect(x, pattern)), "Missing budget heading ", pattern)
}
fb_num <- function(x, group = " ", decimal = ".") {
  v <- x |> str_remove_all(fixed(group)) |> str_replace(fixed(decimal), ".")
  stopif(anyNA(v) || any(!str_detect(v, "^-?[0-9]+([.][0-9]+)?$")), "Review numeric columns.")
  as.numeric(v)
}
fb_line <- function(code, name, scope, pair, scale = 1) {
  stopif(length(pair) != 2 || any(!is.finite(pair)) || any(pair < 0), "Check values for ", code)
  tibble(
    code,
    measure = name,
    sector = scope,
    amount = round(pair[1] * scale, 2),
    prior_amount = round(pair[2] * scale, 2)
  )
}
fb_pdf <- function(file) {
  stopif(
    !requireNamespace("pdftools", quietly = TRUE),
    "Install the optional CRAN package pdftools."
  )
  p <- suppressMessages(pdftools::pdf_text(file))
  stopif(!length(p) || !any(nzchar(p)), "No readable PDF tables.")
  p
}
fb_lines <- function(pages) {
  unlist(strsplit(pages, "\n", fixed = TRUE), use.names = FALSE) |>
    str_remove_all("[\u00ad\u200b]") |>
    str_trim()
}
fb_row <- function(x, pattern) fb_one(grep(pattern, x, value = TRUE), pattern)
fb_fields <- function(x) str_split_1(str_trim(x), "\\s{2,}")
fb_amounts <- function(row, ix) fb_num(fb_fields(str_remove(row, "^.*[.]{3,}"))[ix])

# German federal draft. Economic plans span multiple institutions per page.
fb_germany <- function(feed, year, doc, report) {
  heading <- paste(year, year - 1L, year - 2L)
  if (feed == "DE15") {
    x <- fb_lines(doc[str_detect(doc, "B[.] Ausgaben") & str_detect(doc, "Summe Ausgaben")])
    fb_check(str_squish(x), paste(year, year - 1L))
    ministry <- function(id) fb_amounts(fb_row(x, paste0("^", id, " +Bundesministerium")), 1:2)
    fb_check(x, "^30 +Bundesministerium für Forschung")
    m <- ministry(15)
    h <- fb_lines(doc[str_detect(doc, "Überblick zum Kapitel 1504")])
    fb_check(h, "Forschungsvorhaben und -einrichtungen")
    budget <- bind_rows(
      fb_line("15", "Federal Ministry of Health", "Health ministry", m, 1e3),
      fb_line(
        "30",
        "Federal Ministry of Research, Technology and Space",
        "Research ministry",
        fb_amounts(fb_row(x, "^Raumfahrt[.]"), 1:2),
        1e3
      ),
      fb_line(
        "1504",
        "Health ministry research projects and institutes",
        "Health research",
        fb_amounts(fb_row(h, "^Gesamtausgaben[.]"), 1:2),
        1e3
      )
    )
    if (!is.null(report)) {
      t <- fb_lines(report)
      fb_check(t, paste("Haushaltsjahr", year))
      v <- str_squish(t) |> str_subset("^15 Bundesministerium für Gesundheit [0-9]")
      v <- str_remove(v, "^15 Bundesministerium für Gesundheit ")
      v <- v[str_starts(
        v,
        fixed(format(m[1], big.mark = ".", decimal.mark = ",", scientific = FALSE))
      )]
      z <- fb_num(
        str_split_1(str_remove_all(fb_one(v, "ministry draft reconciliation"), "[+]"), " "),
        "."
      )
      stopif(length(z) != 5 || z[1] + z[4] != z[5], "Check parliamentary amendment.")
      budget <- bind_rows(
        budget,
        fb_line("15_REV", "Federal Ministry of Health", "Health ministry", c(z[5], m[2]), 1e3)
      )
    }
    return(budget)
  }
  pages <- doc[str_detect(doc, "Wirtschaftsplan") & str_detect(doc, "Ausgaben für Investitionen")]
  institutes <- map_dfr(c("DKFZ", "HMGU", "HZI", "MDC", "DZNE", "BIH"), function(id) {
    k <- fixed(paste0("(", id, ")"))
    matches <- str_split_i(pages[str_detect(pages, k)], k, 2)
    plan <- fb_one(str_subset(matches, "^[^\n]*\n[^\n]*Soll[^\n]*Soll[^\n]*Ist"), id)
    block <- fb_lines(str_split_i(plan, fixed("Zu Tgr."), 1))
    fb_check(str_squish(block), paste("Wirtschaftsplan", heading))
    fb_check(block, "1 000 €")
    bind_rows(
      fb_line(
        paste0(id, "_TOTAL"),
        paste(id, "total expenditure"),
        "Institute total",
        fb_amounts(fb_row(block, "^1[.] +Ausgaben[.]"), 1:2),
        1e3
      ),
      fb_line(
        paste0(id, "_CAP"),
        paste(id, "capital expenditure"),
        "Institute capital",
        fb_amounts(fb_row(block, "^1[.][0-9] +Ausgaben für Investitionen"), 1:2),
        1e3
      )
    )
  })
  stopif(
    any(institutes$amount[c(FALSE, TRUE)] > institutes$amount[c(TRUE, FALSE)]),
    "Capital exceeds total plan."
  )
  life <- fb_lines(doc[str_detect(doc, "Titelgruppe 30") & str_detect(doc, "3004")])
  line <- function(code, pattern, label) {
    v <- fb_row(life, paste0("^", code, " +", pattern))
    fb_line(
      str_replace(code, " ", "_"),
      label,
      "Life sciences",
      fb_num(tail(fb_fields(v), 3)[1:2]),
      1e3
    )
  }
  bind_rows(
    institutes,
    line("683 31", "Medizintechnik", "Medical and health technologies"),
    line("685 30", "Gesundheitsforschung", "Health research and global health"),
    line("685 31", "eHealth", "Digital health, data science and bioethics"),
    line("685 32", "Neue Methoden", "Biotechnology and drug discovery")
  )
}

# Non-PDF sources. Finland separates supplementary budgets. The Netherlands
# reports the original proposal (StandOWB) for each year in thousands of euros.
fb_structured <- function(feed, year, path) {
  if (feed == "IE") {
    html <- read_file(path)
    vector <- function(key) {
      entry <- fb_one(str_match(html, key)[, 2], key)
      fb_num(str_split_1(str_remove(str_trim(entry), ",$"), ","))
    }
    years <- vector("categories:\\s*\\[([0-9, ]+)\\]")
    series <- function(name) {
      v <- vector(paste0("name:\\s*'", name, "',\\s*data:\\s*\\[([0-9., ]+)\\]"))
      stopif(
        length(v) != length(years) || !identical(as.numeric(tail(years, 2)), c(year - 1, year)),
        "Ireland year labels changed."
      )
      rev(tail(v, 2))
    }
    fb_check(html, paste(year, "Health Expenditure"))
    total <- series("Total")
    cap <- series("Capital")
    stopif(any(abs(cap + series("Current") - total) > 1), "Irish health totals disagree.")
    return(bind_rows(
      fb_line("HEALTH", "Health expenditure", "Health system", total),
      fb_line("CAP", "Health capital expenditure", "Health capital", cap)
    ))
  }
  df <- suppressMessages(read_delim(
    path,
    num_threads = 1,
    delim = ";",
    col_types = cols(.default = "c"),
    locale = locale(encoding = "ISO-8859-1"),
    show_col_types = FALSE,
    progress = FALSE
  ))
  stopif(nrow(problems(df)) > 0, "Review budget CSV fields.")
  if (feed == "NL") {
    item <- function(chapter, id, pattern, measure, scope) {
      z <- df |>
        filter(
          VUO == "U",
          HoofdstukRomeins == chapter,
          Artikelnummer == id,
          str_detect(Artikelnaam, pattern),
          Begrotingsjaar %in% c(year, year - 1L)
        ) |>
        arrange(desc(Begrotingsjaar))
      stopif(
        !identical(as.integer(z$Begrotingsjaar), c(year, year - 1L)),
        "Check Dutch budget years."
      )
      fb_line(paste0(chapter, id), measure, scope, fb_num(z$StandOWB), 1e3)
    }
    return(bind_rows(
      item(
        "VIII",
        "16",
        "Onderzoek en wetenschapsbeleid",
        "Research and science policy",
        "Research"
      ),
      item("VIII", "7", "Wetenschappelijk onderwijs", "University education", "Universities"),
      item("XVI", "1", "Volksgezondheid", "Public health", "Health system")
    ))
  }
  prior <- paste("Aiemmin budjetoitu", year - 1L)
  require_cols(df, c("Määräraha", prior))
  item <- function(chapter, id, pattern, measure, scope) {
    z <- df |>
      filter(
        .data[[names(df)[1]]] == substr(feed, 3, 4),
        Menoluvun_numero == chapter,
        Menomomentin_numero == id,
        str_detect(Menomomentin_nimi, pattern)
      )
    fb_line(paste0(chapter, id), measure, scope, fb_num(c(z$Määräraha, z[[prior]])))
  }
  names(df)[1:6] <- str_replace_all(names(df)[1:6], " ", "_")
  if (feed == "FI29") {
    bind_rows(
      item("40", "50", "yliopistojen", "University operating funding", "Universities"),
      item("40", "51", "Akatemian tutkimus", "Research Council research appropriations", "Research")
    )
  } else {
    bind_rows(
      item(
        "03",
        "04",
        "hyvinvoinnin laitoksen",
        "THL operating expenses",
        "Public health institute"
      ),
      item(
        "03",
        "50",
        "Työterveyslaitoksen",
        "Occupational Health Institute subsidy",
        "Public health institute"
      )
    )
  }
}

# Polish annex 2 is published inside a ZIP. Read only the expenditure
# summary from each proposal, never the breakdown by administrator.
fb_poland <- function(path, year) {
  files <- unzip(path, list = TRUE)$Name
  entry <- fb_one(
    str_subset(files, regex("(^|/)zal 2/zal_2 (1[.] |str_1[.])[^/]*pdf$", ignore_case = TRUE)),
    "Polish expenditure annex"
  )
  stopif(str_detect(entry, "[.][.]|^/|:|\\\\"), "Invalid ZIP member.")
  tmp <- mkdir(tempfile())
  on.exit(unlink(tmp, recursive = TRUE))
  x <- fb_lines(fb_pdf(unzip(path, files = entry, exdir = tmp, junkpaths = TRUE)))
  fb_check(str_squish(x), paste("WYDATKI BUDŻETU PAŃSTWA NA ROK", year))
  fb_check(x, "tysiącach złotych")
  map_dbl(c("^730 +Szkolnictwo wyższe i nauka", "^851 +Ochrona zdrowia"), function(pat) {
    v <- str_trim(str_remove(fb_row(x, pat), pat))
    fb_num(fb_fields(v)[1])
  })
}

# Each edition must identify its own fiscal years and units. Match headings
# and budget codes, never printed page numbers or absolute spreadsheet rows.
fb_national <- function(feed, year, doc, other) {
  x <- fb_lines(doc)
  s <- str_squish(x)
  past <- year - 1L
  loc <- function(pattern, lines = 0L) {
    i <- grep(pattern, x)
    stopif(length(i) != 1L, "Ambiguous section ", pattern)
    s[i + 0:lines]
  }
  if (startsWith(feed, "AT")) {
    fb_check(s, paste("Bundesvoranschlag", year))
    fb_check(s, paste(year, past, year - 2, year, past, year - 2))
    fb_check(s, "Millionen Euro")
    revenues <- grep("^Einzahlungen/Erträge je GB ", s)
    stopif(length(revenues) != 1L, "Check Austrian cash budget headings.")
    expenses <- head(s, revenues - 1L)
    cash <- function(pattern) {
      r <- fb_one(
        str_subset(
          expenses,
          paste0(pattern, " [0-9.,]+ [0-9.,]+ [0-9.,]+ [0-9.,]+ [0-9.,]+ [0-9.,]+$")
        ),
        pattern
      )
      fb_num(tail(str_split_1(r, " "), 6)[1:2], ".", ",")
    }
    if (startsWith(feed, "AT24")) {
      return(fb_line(
        "UG24",
        "Federal health division",
        "Health system",
        cash("^Ausz[.]/Aufw[.] nach ökon[.] Gliederung"),
        1e6
      ))
    }
    return(bind_rows(
      fb_line("3102", "Tertiary education", "Universities", cash("^31[.]02 Tertiäre Bildung"), 1e6),
      fb_line(
        "3103",
        "Research and development",
        "Research",
        cash("^31[.]03 Forschung und Entwicklung"),
        1e6
      )
    ))
  }
  if (startsWith(feed, "SE")) {
    item <- function(id, name, label) {
      a <- loc(paste0("Anslagsutveckling +", id, " +", name), 10)
      fb_check(a, "Tusental kronor")
      new <- str_remove(fb_row(a, paste0("^", year, " Förslag ")), "^.*Förslag ")
      old <- str_match(
        fb_row(a, paste0("^", past, " Anslag ")),
        "Anslag ([0-9]{1,3}(?: [0-9]{3})+)[1-9]? Utgiftsprognos"
      )[, 2]
      fb_line(str_replace(id, ":", "_"), label, "Research", fb_num(c(new, old)), 1e3)
    }
    if (feed == "SE09") {
      return(item("6:2", "Forskningsrådet", "Forte research grants"))
    }
    return(bind_rows(
      item("2:4", "Uppsala", "Uppsala research and doctoral training"),
      item("2:6", "Lunds", "Lund research and doctoral training"),
      item("2:16", "Karolinska", "Karolinska research and doctoral training"),
      item("3:1", "Vetenskapsrådet", "Swedish Research Council research and information")
    ))
  }
  if (startsWith(feed, "DK")) {
    fb_check(s, paste("for finansåret", year))
    account <- function(id, label, title, kind, scope) {
      i <- tail(
        grep(paste0("^", str_replace_all(id, fixed("."), "[.]"), "[.] ", label, " [(]"), s),
        1
      )
      stopif(!length(i), "Account missing ", id)
      headers <- which(str_detect(s, paste("Mio. kr.", year - 3, year - 2, past, year, year + 1)))
      j <- min(headers[headers > i], Inf)
      stopif(j - i > 120 || !str_detect(s[j - 1], "R R B F BO1"), "Check Danish column order.")
      values <- str_split_1(fb_row(s[j + 1:6], paste0("^", kind, " ")), " ")
      stopif(length(values) != 8, "Check Danish units.")
      fb_line(str_remove_all(id, fixed(".")), title, scope, fb_num(values[c(5, 4)], ".", ","), 1e6)
    }
    if (feed == "DK16") {
      return(account(
        "16.35.01",
        "Statens Serum Institut",
        "Statens Serum Institut net appropriation",
        "Nettoudgiftsbevilling",
        "Public health institute"
      ))
    }
    return(account(
      "19.41.12",
      "Danmarks Frie Forskningsfond",
      "Independent Research Fund appropriation",
      "Udgiftsbevilling",
      "Research"
    ))
  }
  if (feed == "MT") {
    fb_check(s, paste(year - 2, past, year))
    item <- function(code, name, label, scope) {
      v <- fb_row(s, paste0("^", code, " ", name, " [0-9,]+ [0-9,]+ [0-9,]+$"))
      fb_line(code, label, scope, fb_num(rev(tail(str_split_1(v, " "), 2)), ","))
    }
    return(bind_rows(
      item(
        "5228",
        "University of Malta Academic Research Fund",
        "University of Malta Academic Research Fund",
        "Research"
      ),
      item("6701", "University of Malta", "University of Malta recurrent grant", "Universities")
    ))
  }
  if (feed == "LT") {
    fb_check(s, paste(past, "m.", year, "m."))
    fb_check(s, "tūkst. eurų")
    item <- function(id, name, label, scope) {
      v <- str_split_1(
        str_trim(str_remove(fb_row(s, paste0("^", name, " [0-9]")), fixed(name))),
        " "
      )
      z <- fb_num(v[1:3], ".")
      stopif(z[2] - z[1] != z[3], "Lithuanian change column does not reconcile.")
      fb_line(id, label, scope, z[2:1], 1e3)
    }
    return(bind_rows(
      item("LMT", "Lietuvos mokslo taryba", "Research Council of Lithuania", "Research"),
      item("VU", "Vilniaus universitetas", "Vilnius University", "Universities"),
      item(
        "LSMU",
        "Lietuvos sveikatos mokslų",
        "Lithuanian University of Health Sciences",
        "Universities"
      ),
      item(
        "NVI",
        "Nacionalinis vėžio institutas",
        "National Cancer Institute",
        "Public health institute"
      )
    ))
  }
  if (feed == "LU") {
    fb_check(s, paste("Article Code", year - 2, past, year))
    item <- function(id, pat, name, scope) {
      v <- loc(pat, 4)
      r <- fb_row(v, "[0-9.]+ [0-9.]+ [0-9.]+$")
      fb_line(id, name, scope, fb_num(rev(tail(str_split_1(r, " "), 2)), "."))
    }
    return(bind_rows(
      item(
        "41014",
        "^41[.]014 +04[.]60 +Dotation au Fonds national de la recherche",
        "National Research Fund grant",
        "Research"
      ),
      item(
        "41024",
        "^41[.]024 +04[.]60 .*Luxembourg Institute of Health",
        "Luxembourg Institute of Health grant",
        "Public health institute"
      )
    ))
  }
  if (feed == "EE") {
    fb_check(s, paste(past, "RE", year, "RE"))
    fb_check(s, "tuhandetes eurodes")
    item <- function(code, pattern, label, scope) {
      v <- fb_fields(fb_row(x, pattern))
      j <- which(str_detect(v, "^-[0-9]"))[1]
      a <- fb_num(v[j + 1:3])
      stopif(abs(a[2] - a[1] - a[3]) > 1 || any(a[1:2] > 0), "Estonian expense signs changed.")
      fb_line(code, label, scope, -a[2:1], 1e3)
    }
    return(bind_rows(
      item("ETAG", "^10[.]88 +Teadussüsteemi programm", "Research system programme", "Research"),
      item(
        "TAI",
        "^19[.]13 +Tervise Arengu Instituut",
        "National Institute for Health Development operating costs",
        "Public health institute"
      )
    ))
  }
  if (feed == "PT") {
    a <- loc("^Quadro .*Saúde [(]PL[0-9]+[)] .*Conta do .*Legado$", 36)
    fb_check(a, paste(past, year))
    fb_check(a, "milhões de euros")
    fb_check(a, "Estimativa Orçamento")
    item <- function(code, pat, label, scope) {
      v <- fb_fields(fb_row(
        x[grep("^Quadro .*Saúde [(]PL[0-9]+[)] .*Conta do .*Legado$", x) + 1:36],
        pat
      ))
      a <- fb_num(v[2:5], " ", ",")
      fb_line(code, label, scope, a[c(3, 1)], 1e6)
    }
    return(bind_rows(
      item(
        "HEALTH",
        "^Despesa total consolidada",
        "Health programme including recovery plan",
        "Health system"
      ),
      item("CAP", "^Despesa de capital", "Health capital including recovery plan", "Health capital")
    ))
  }
  if (feed == "SI") {
    read_si <- function(p, y) {
      a <- str_squish(fb_lines(p))
      fb_check(head(a, 6), as.character(y))
      fb_check(a, "v EUR")
      segment <- a[which(str_detect(a, "^3370 Ministrstvo za izobraževanje"))[1] + 0:15]
      lines <- c(
        fb_row(a, "^27 MINISTRSTVO ZA ZDRAVJE [0-9.]+$"),
        fb_row(segment, "^050201 Raziskovalni programi"),
        fb_row(segment, "^050204 Podporno okolje")
      )
      fb_num(str_extract(lines, "[0-9.]+$"), ".")
    }
    v <- cbind(read_si(doc, year), read_si(other, past))
    return(bind_rows(
      fb_line("27", "Health ministry", "Health ministry", v[1, ]),
      fb_line("050201", "Research programmes and projects", "Research", v[2, ]),
      fb_line("050204", "Research support and infrastructure", "Research infrastructure", v[3, ])
    ))
  }
  stop("No reader for ", feed)
}


# Release discovery is separate from extraction. New annual releases need
# both a unique document link and the expected dates inside the document.
fb_discover <- function(feed, y, download) {
  country <- substr(feed, 1, 2)
  part <- substr(feed, 3, 4)
  links <- function(site, pattern, by_text = FALSE) {
    nodes <- read_html(download(site)) |> xml_find_all("//a[@href]")
    urls <- url_absolute(xml_attr(nodes, "href"), site)
    z <- if (by_text) str_squish(xml_text(nodes)) else urls
    unique(urls[!is.na(urls) & !is.na(z) & str_detect(z, regex(pattern, ignore_case = TRUE))])
  }
  find <- function(...) fb_one(links(...), paste(feed, y, "release"))
  edition <- function(a, b = "") c(url = unname(a), second = unname(b))
  sitemap <- function(url) {
    f <- download(url)
    if (endsWith(url, ".gz")) {
      f <- gzfile(f, "rb")
      on.exit(close(f))
    }
    read_xml(f) |> xml_find_all("//*[local-name()='loc']") |> xml_text()
  }
  if (country == "DE") {
    index <- sitemap("https://www.bundestag.de/service-sitemap-de-sitemap_index.xml")
    archive <- unique(unlist(map(index, sitemap)))
    pages <- str_subset(archive, paste0("/textarchiv/", y - 1, "/kw[0-9]+-de-gesundheit-[0-9]+$"))
    site <- fb_one(tail(sort(pages), 1), "Bundestag health debate")
    draft <- find(site, paste0(" - Gesetzentwurf: Entwurf .*Haushaltsjahr ", y, " "), TRUE)
    report <- links(site, paste0(" - Bericht: .*Haushaltsjahr ", y, " "), TRUE)
    return(edition(draft, if (feed == "DE15" && length(report) == 1L) report else ""))
  }
  if (country == "AT") {
    home <- "https://www.bmf.gv.at/themen/budget.html"
    entry <- find(home, paste0("/budget-[0-9-]*", y, "[0-9-]*[.]html$"))
    toc <- find(entry, paste0("bfg", y, "/teilhefte/_start_teilhefte.htm"))
    return(edition(find(toc, paste0("/UG", part, "_Teilheft_", y, ".pdf$"))))
  }
  if (country == "DK") {
    entries <- sitemap("https://fm.dk/sitemap/")
    page <- fb_one(
      str_subset(entries, paste0("/forslag-til-finanslov-for-finansaaret-", y, "/$")),
      "Danish proposal"
    )
    return(edition(find(page, paste0("/", part, "-[^/]+[.]pdf$"))))
  }
  if (country == "SE") {
    home <- "https://www.regeringen.se/sveriges-regering/finansdepartementet/statens-budget/"
    bill <- fb_one(
      str_subset(links(home, paste("Budgetpropositionen för", y), TRUE), "/proposition/"),
      "Swedish bill"
    )
    return(edition(find(bill, paste0("utgiftsomrade-", as.integer(part), "-.*[.]pdf$"))))
  }
  if (country == "PL") {
    bill <- function(yr) {
      page <- find(
        "https://www.gov.pl/web/finanse/ustawy-budzetowe",
        paste0("/budzet-na-", yr, "$")
      )
      bills <- find(page, "^Projekty ustaw$", TRUE)
      gov <- find(bills, "Projekt przekazany do Sejmu", TRUE)
      find(gov, paste0("^Projekt ustawy budżetowej na rok ", yr, ".*[.]zip"), TRUE)
    }
    return(edition(bill(y), bill(y - 1L)))
  }
  if (country == "SI") {
    home <- "https://www.gov.si/teme/sprejeti-proracun/sprejeti-proracuni-republike-slovenije/"
    bill <- function(yr, stage) {
      page <- find(
        home,
        paste0("^", stage, " proračuna Republike Slovenije za leto ", yr, "$"),
        TRUE
      )
      find(page, "^Posebni del proračuna$", TRUE)
    }
    return(edition(bill(y, "Spremembe"), bill(y - 1L, "Rebalans")))
  }
  if (country == "LT") {
    page <- find(
      "https://finmin.lrv.lt/lt/veiklos-sritys/biudzetas/biudzetu-projektai/",
      paste0("^", y, ".*biudžeto projektas"),
      TRUE
    )
    return(edition(find(page, paste0("^", y - 1, ".*pokyčiai pagal asignavimų valdytojus"), TRUE)))
  }
  url <- switch(
    country,
    FI = paste0(
      "https://budjetti.vm.fi/indox/opendata/",
      y,
      "/tae/hallituksenEsitys/",
      y,
      "-tae-hallituksenEsitys-",
      part,
      ".csv"
    ),
    NL = find(
      "https://www.rijksfinancien.nl/open-data/Rijksbegrotingsstaten",
      paste0("Begrotingsstaten_[0-9]+-", y, ".csv$")
    ),
    IE = paste0("https://www.whereyourmoneygoes.gov.ie/en/health/", y, "/"),
    EE = find(
      paste0("https://fin.ee/", y, "-riigieelarve"),
      "eelnõu seletuskiri koos lisadega[.]pdf",
      TRUE
    ),
    LU = find(
      paste0("https://budget.public.lu/lb/budget", y, "/links-dokumenter.html"),
      paste0("budget-", y, "-vol1[^/]*.pdf$")
    ),
    MT = find(
      paste0("https://finance.gov.mt/budget", y %% 100, "/"),
      paste0(y, "-Financial-Estimates-Draft.pdf$")
    ),
    PT = find("https://www.oe.gov.pt/documentos/", paste0("/relatorio-oe", y %% 100, ".pdf$")),
    stop("Unsupported budget source ", feed)
  )
  edition(url)
}

# Only public publisher domains used by the supported readers may be fetched.
fb_downloader <- function(end) {
  indexes <- tempfile(paste0("budget-index-", end, "-"))
  hosts <- c(
    "www.bundestag.de",
    "dserver.bundestag.de",
    "www.bmf.gv.at",
    "service.bmf.gv.at",
    "fm.dk",
    "www.regeringen.se",
    "fin.ee",
    "www.fin.ee",
    "www.gov.pl",
    "www.gov.si",
    "finmin.lrv.lt",
    "budjetti.vm.fi",
    "www.rijksfinancien.nl",
    "www.whereyourmoneygoes.gov.ie",
    "budget.public.lu",
    "finance.gov.mt",
    "www.oe.gov.pt"
  )
  function(url) {
    parts <- httr2::url_parse(url)
    stopif(
      !identical(parts$scheme, "https") ||
        !parts$hostname %in% hosts ||
        !is.null(parts$username) ||
        !is.null(parts$port),
      "Use an official HTTPS budget URL."
    )
    # Reuse published documents by URL. Recheck indexes on each annual run.
    fixed_url <- str_detect(url, "[.](pdf|csv)$|/attachment/|/health/[0-9]+/$")
    dir <- mkdir(if (fixed_url) file.path(cache_home, "budgets", "editions") else indexes)
    path <- file.path(dir, paste0(digest::digest(url, algo = "sha256", serialize = FALSE), ".bin"))
    if (!file.exists(path)) {
      pause_host(parts$hostname, .4)
      replace_file(path, function(file) {
        resp <- request(url) |>
          req_user_agent("AcademicGovernmentMonitor/6.0 (public budget data)") |>
          req_timeout(if (str_detect(url, "dserver")) 300 else 90) |>
          req_retry(max_tries = 2, max_seconds = 100) |>
          req_perform(path = file)
        stopif(file.size(file) == 0, "Empty budget response.")
        if (fixed_url) {
          magic <- readBin(file, "raw", n = 5)
          if (endsWith(url, ".pdf")) {
            stopif(!identical(magic, charToRaw("%PDF-")), "Expected an official PDF.")
          }
          if (str_detect(url, "/attachment/")) {
            stopif(!identical(head(magic, 2), charToRaw("PK")), "Expected a ZIP of budget annexes.")
          }
        }
      })
    }
    path
  }
}

fb_reader <- function(download) {
  cache <- new.env(parent = emptyenv())
  pdf <- function(url) {
    if (is.null(cache[[url]])) {
      cache[[url]] <- fb_pdf(download(url))
    }
    cache[[url]]
  }
  function(feed, year, url, second) {
    if (feed %in% c("IE", "FI29", "FI33", "NL")) {
      return(fb_structured(feed, year, download(url)))
    }
    if (feed == "PL") {
      x <- fb_poland(download(url), year)
      y <- fb_poland(download(second), year - 1L)
      return(bind_rows(
        fb_line("730", "Higher education and science", "Research", c(x[1], y[1]), 1e3),
        fb_line("851", "State budget health expenditure", "Health system", c(x[2], y[2]), 1e3)
      ))
    }
    doc <- pdf(url)
    other <- if (nzchar(second)) pdf(second) else NULL
    if (startsWith(feed, "DE")) {
      return(fb_germany(feed, year, doc, other))
    }
    fb_national(feed, year, doc, other)
  }
}


# Store successful extracts separately from the core panel. Switching budgets
# on or off, or pinning a different edition, never invalidates US searches.
fb_key <- function(row) {
  paste(row$feed, row$year, row$Auto, row$url, row$second, sep = "|", recycle0 = TRUE)
}

fb_collect <- function(settings, end, download = fb_downloader(end), discover = TRUE) {
  parse <- fb_reader(download)
  yr <- as.integer(substr(end, 1, 4))
  collect <- function(row) {
    feed <- row$feed
    y <- row$year
    urls <- c(url = row$url, second = row$second)
    flag <- ""
    attempt <- function(y) {
      tryCatch(
        {
          u <- fb_discover(feed, y, download)
          # Retain the verified revision if it has moved off the debate page.
          if (feed == "DE15" && y == row$year && u[["url"]] == row$url && !nzchar(u[["second"]])) {
            u["second"] <- row$second
          }
          list(year = y, urls = u, data = parse(feed, y, u[["url"]], u[["second"]]))
        },
        error = function(e) NULL
      )
    }
    found <- NULL
    if (discover && row$Auto == "Yes") {
      # In the first part of a year, the next bill is usually not out yet.
      for (candidate in c(yr + 1L, yr)) {
        if (candidate < y) {
          next
        }
        found <- attempt(candidate)
        if (!is.null(found)) break
      }
      if (is.null(found)) {
        flag <- "Release check failed. Using linked edition."
      } else {
        y <- found$year
        urls <- found$urls
        if (y < yr + 1L) flag <- "Next fiscal year unverified. Showing current year."
      }
    }
    data <- if (!is.null(found)) {
      found$data
    } else {
      tryCatch(
        parse(feed, y, urls[["url"]], urls[["second"]]),
        error = function(e) e
      )
    }
    in_range <- y >= yr && (y <= yr + 1L || (feed %in% c("AT24B", "AT31B") && y == yr + 2L))
    if (inherits(data, "error")) {
      flag <- paste("Review source.", str_trunc(str_squish(conditionMessage(data)), 150))
      data <- tibble(
        code = "CHECK",
        measure = row$Coverage,
        sector = "Source check",
        amount = NA_real_,
        prior_amount = NA_real_
      )
    } else if (y < yr) {
      flag <- "Stale edition. Review FY and source links."
    } else if (!in_range) {
      flag <- "Outside report horizon. Check fiscal year."
    }
    if (nzchar(flag)) {
      message(feed, " | ", flag)
    }
    data |>
      mutate(
        key = fb_key(row),
        budget_feed = feed,
        period = as.character(y),
        source_url = if_else(code == "15_REV", urls[["second"]], urls[["url"]]),
        prior_url = if (feed %in% c("PL", "SI")) urls[["second"]] else urls[["url"]],
        budget_checked = as.character(Sys.Date()),
        flag = flag,
        eligible = is.finite(amount) & in_range
      )
  }
  map_dfr(seq_len(nrow(settings)), function(i) collect(settings[i, ]))
}

# Start with the shipped comparisons, then apply successful updates in report
# order. Never import a later report's edition into a backdated workbook.
fb_saved <- function(end) {
  example <- "snapshot/2026-11/forward.rds"
  stopif(
    !identical(sha(example), readLines("snapshot/2026-11/forward.sha256", n = 1L)),
    "Incomplete budget snapshot. Download the full project."
  )
  saved <- readRDS(example)
  if (end < "2026-11") {
    saved$data <- saved$data[0, ]
    for (name in c("lines", "initial", "payment", "files")) {
      saved$plf[[name]] <- saved$plf[[name]][0, ]
    }
  }
  files <- list.files("cache/budgets", pattern = "^[0-9]{4}-[0-9]{2}[.]rds$")
  for (file in sort(files[substr(files, 1, 7) <= end])) {
    batch <- readRDS(file.path("cache", "budgets", file))
    # Earlier versions stored the non-French rows as a single data frame.
    if (is.data.frame(batch)) {
      batch <- list(data = batch)
    }
    saved$data <- bind_rows(batch$data, anti_join(saved$data, batch$data, by = "key"))
    if (!is.null(batch$plf)) saved$plf <- batch$plf
  }
  saved
}

forward_budgets <- function(end, run = FALSE) {
  config <- forward_inputs()
  sources <- config |> filter(feed != "FR")
  sources$key <- fb_key(sources)
  france <- "FR" %in% config$feed
  saved <- fb_saved(end)
  data <- saved$data
  if (run && nrow(config)) {
    message("Checking ", nrow(config), " annual budget sources")
    if (nrow(sources)) {
      prepare_country_reader()
      data <- fb_collect(sources, end)
      # Show failures in this run. Keep each last successful pair for later use.
      good <- filter(data, is.finite(amount))
      saved$data <- bind_rows(good, anti_join(saved$data, good, by = "key"))
    }
    if (france) {
      checked <- as.character(Sys.Date())
      updated <- tryCatch(plf_pull(checked), error = function(e) {
        warning("French budget check failed. Keeping saved edition. ", conditionMessage(e))
        NULL
      })
      if (!is.null(updated)) {
        saved$plf <- updated
        saved$plf$checked <- checked
      }
    }
    cache <- file.path("cache", "budgets", paste0(end, ".rds"))
    replace_file(cache, function(path) saveRDS(saved, path))
  } else {
    message("Skipping annual budget downloads. Using saved comparisons.")
    missing <- anti_join(sources, data, by = "key")$feed
    if (france && !nrow(saved$plf$lines)) {
      missing <- c(missing, "FR")
    }
    if (length(missing)) {
      message(
        "No saved match for ",
        paste(missing, collapse = ", "),
        ". Set run_forward_budgets to TRUE to fetch these sources."
      )
    }
  }
  yr <- as.integer(substr(end, 1, 4))
  publishers <- c(
    AT = "BMF",
    DE = "Bundestag",
    DK = "Finansministeriet",
    EE = "Rahandusministeerium",
    FI = "Valtiovarainministeriö",
    IE = "Where Your Money Goes",
    LT = "Finansų ministerija",
    LU = "Budget Luxembourg",
    MT = "Ministry for Finance",
    NL = "Rijksfinanciën",
    PL = "Ministerstwo Finansów",
    PT = "Orçamento do Estado",
    SE = "Regeringen",
    SI = "Ministrstvo za finance"
  )
  rows <- tibble()
  if (nrow(sources)) {
    rows <- data |>
      inner_join(
        select(sources, key, country, basis, prior_basis),
        by = "key",
        relationship = "many-to-one"
      ) |>
      mutate(
        series = paste("FB", str_remove(budget_feed, "B$"), code, sep = "_"),
        source = unname(publishers[country]),
        frequency = "Annual",
        currency = recode(country, DK = "DKK", PL = "PLN", SE = "SEK", .default = "EUR"),
        detail = code,
        forward_budget = TRUE,
        eligible = eligible & as.integer(period) >= yr,
        flag = case_when(
          as.integer(period) < yr &
            is.finite(amount) ~ "Stale edition. Review FY and source links.",
          as.integer(period) == yr &
            flag == "" ~ "Next fiscal year unverified. Showing current year.",
          TRUE ~ flag
        ),
        basis = if_else(code == "15_REV", "Committee revision", basis)
      ) |>
      # The second Austrian budget year may also become the main edition.
      arrange(desc(eligible), budget_feed) |>
      distinct(series, period, .keep_all = TRUE) |>
      select(-key, -code)
  }
  list(rows = rows, fr = france, plf = saved$plf)
}
