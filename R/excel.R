# Workbook structure and date conventions ----------------------------------

# The full workbook is a set of independent source tables. Never join a monthly
# total onto detail records or expand papers by the number of grants or topics.
data_names <- c(
  "PubMed" = "tblPubMed",
  "NIH" = "tblNIH",
  "NSF" = "tblNSF",
  "Contracts" = "tblContracts",
  "US monthly" = "tblUSMonthly",
  "European grants" = "tblEuropeanGrants",
  "EU funding" = "tblEUFunding"
)
# Use calendar dates in Excel. Keep native years, budget periods and call codes
# as text where the source reports less than a full date.
data_date <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  x[x == ""] <- NA_character_
  days <- unique(x)
  d <- as.Date(days, "%Y-%m-%d")
  stopif(
    any(!is.na(days) & (is.na(d) | format(d, "%Y-%m-%d") != days)),
    "Unexpected full date. Check the release."
  )
  d[match(x, days)]
}

data_month <- function(x) data_date(paste0(x, "-01"))
# Label the latest two complete 12-month windows for PivotTable columns.
# Earlier observations stay available by month. Keep the regional cutoffs distinct.
add_year_end <- function(data, end) {
  latest <- first_day(end)
  prior <- first_day(shift(end, -12L))
  start <- first_day(shift(end, -24L))
  data |>
    mutate(
      year_ended = case_when(month > prior ~ latest, month > start ~ prior, TRUE ~ as.Date(NA))
    )
}

build_tables <- function(records) {
  validate_records(records)
  # Read the same fixed input on live and cached runs, including older snapshots.
  cohort <- eu_cohort()
  grants <- europe_grant_table(records, cohort) |>
    add_year_end(records$europe$cut) |>
    relocate(eu_cohort, .after = year_ended)
  tables <- list(
    PubMed = paper_table(records) |> add_year_end(records$end),
    NIH = nih_table(records) |> add_year_end(records$end),
    NSF = nsf_table(records),
    Contracts = contract_table(records),
    "US monthly" = monthly_inputs(records),
    "European grants" = grants,
    "EU funding" = eu_funding_table(records, grants, cohort)
  )
  check_data_tables(tables, records)
  tables
}

# US monthly | chart values and same-month comparisons ---------------------

# Each row is one calendar month. Compute annual growth on full history before
# filtering down to the number of visible months requested in run_monitor.R.
trailing_growth <- function(x) {
  trailing <- as.numeric(stats::filter(x, rep(1, 12), sides = 1))
  prior <- lag(trailing, 12L)
  if_else(prior > 0, trailing / prior - 1, NA_real_)
}

monthly_inputs <- function(records) {
  awards <- records$nih |>
    filter(reason == "In scope") |>
    mutate(new_project = type == "1" & mechanism == "RP") |>
    group_by(month) |>
    summarise(
      nih_award_count = n(),
      nih_awards_usd = sum(amount),
      nih_new_project_count = sum(new_project),
      nih_new_project_usd = sum(amount[new_project]),
      nih_multiyear_usd = sum(amount[myf == "Y"]),
      nih_s10_count = sum(activity == "S10"),
      nih_s10_usd = sum(amount[activity == "S10"]),
      .groups = "drop"
    )
  papers <- records$papers |> filter(in_panel) |> count(month, name = "pubmed_panel_count")
  monthly <- records$mts |>
    left_join(select(records$background, month, all_pubmed), by = "month") |>
    left_join(select(records$nsf_status, month, award_count = records), by = "month") |>
    left_join(select(records$fed$audit, month, api_actions, api_net), by = "month") |>
    arrange(month) |>
    transmute(
      month,
      nih_net_outlays_usd = outlays,
      pubmed_entries = all_pubmed,
      nsf_awards = award_count,
      contract_actions = api_actions,
      contract_obligations_usd = api_net,
      nih_gross_outlays_usd = gross,
      nih_fytd_usd = fytd,
      nih_prior_fytd_usd = prior_fytd,
      fy = fy_of(month),
      treasury_line = as.character(line_code_nbr)
    ) |>
    left_join(awards, by = "month") |>
    left_join(papers, by = "month") |>
    mutate(
      across(nih_award_count:pubmed_panel_count, ~ replace_na(.x, 0)),
      month = data_month(month),
      prior_year_month = lag(month, 12L),
      prior_outlays_usd = lag(nih_net_outlays_usd, 12L),
      prior_new_project_count = lag(nih_new_project_count, 12L),
      prior_nsf_awards = lag(nsf_awards, 12L),
      prior_contract_obligations_usd = lag(contract_obligations_usd, 12L),
      prior_pubmed_panel_count = lag(pubmed_panel_count, 12L),
      nih_outlays_ttm_yoy = trailing_growth(nih_net_outlays_usd),
      nih_awards_ttm_yoy = trailing_growth(nih_awards_usd)
    )
  arrange(monthly, desc(month))
}

# PubMed, NIH, NSF and contract detail -------------------------------------

# Aggregate search IDs and grant references before joining. A paper with
# multiple search matches or grants still appears once per PMID.
paper_table <- function(records) {
  hits <- records$hits |>
    group_by(pmid) |>
    summarise(search_ids = join_txt(ID), .groups = "drop")
  grants <- records$grants |>
    group_by(pmid) |>
    summarise(
      grant_ids = join_txt(grant_id),
      matched_cores = join_txt(core[match_in_window %in% TRUE]),
      grant_agencies = join_txt(agency),
      .groups = "drop"
    )
  records$papers |>
    left_join(hits, by = "pmid", relationship = "one-to-one") |>
    left_join(grants, by = "pmid", relationship = "one-to-one") |>
    arrange(desc(edat), desc(pmid)) |>
    transmute(
      month = data_month(month),
      pmid,
      in_panel,
      topics,
      named,
      named_tickers,
      watch_tickers,
      title,
      journal,
      edat = data_date(edat),
      first_author,
      workflows,
      search_ids,
      grant_ids,
      matched_cores,
      grant_agencies,
      first_affiliation,
      mesh,
      types,
      review_article,
      preprint,
      notice,
      corrections,
      older_deposit,
      comparison,
      clinical_evidence,
      epub = data_date(epub),
      issue_date,
      doi,
      url
    )
}

nih_table <- function(records) {
  # Retain the existing notice-date, parent-grant, mechanism and FY filters.
  # Use static organisation identifiers and the existing S10 classification.
  instruments <- instrument_table(records$nih, records$cfg$tech, records$cfg$mfr)
  x <- records$nih |>
    filter(reason == "In scope") |>
    left_join(
      select(instruments, appl_id, technology, platform, replace_upgrade),
      by = "appl_id",
      relationship = "one-to-one"
    ) |>
    arrange(desc(notice), desc(amount), appl_id)
  rank <- records$cfg$cohort$rank[match(x$org_id, records$cfg$cohort$org_id)]
  x |>
    transmute(
      month = data_month(month),
      appl_id,
      award_usd = amount,
      org,
      institute,
      activity,
      mechanism,
      type,
      myf,
      core,
      notice = data_date(notice),
      fy,
      project,
      title,
      org_id,
      state,
      country,
      org_class,
      org_type,
      cohort_rank = if_else(org_type == "10" & country == "UNITED STATES", .env$rank, NA_integer_),
      direct_usd = direct,
      indirect_usd = indirect,
      funding,
      technology,
      platform,
      replace_upgrade,
      project_start = data_date(project_start),
      project_end = data_date(project_end),
      budget_start = data_date(budget_start),
      budget_end = data_date(budget_end),
      contact_pi_id,
      pi_ids,
      opportunity,
      grant_mentions = grant_labels(mention_ids, records$mention_rules),
      platform_owners = grant_labels(mention_ids, records$mention_rules, TRUE),
      abstract_available
    )
}

nsf_table <- function(records) {
  records$nsf |>
    arrange(desc(award_date), id) |>
    transmute(
      month = data_month(month),
      award_id = id,
      org,
      program,
      mri,
      estimated_cost_usd = estimated_cost,
      cumulative_obligations_usd = cumulative_obligations,
      award_date = data_date(award_date),
      transaction,
      title,
      url
    )
}

contract_table <- function(records) {
  suppliers <- tag_suppliers(records$fed$data$recipient, records$cfg$aliases)
  records$fed$data |>
    left_join(suppliers, by = c("recipient" = "vendor"), relationship = "many-to-one") |>
    arrange(desc(action), desc(obligation), key, mod) |>
    transmute(
      month = data_month(month),
      department,
      obligation_usd = obligation,
      supplier,
      recipient,
      agency,
      action_date = data_date(action),
      award_id,
      modification = mod,
      award_type,
      psc,
      uei,
      description,
      award_key = key,
      url
    )
}

# European grants | one allocation or grant per row ------------------------

europe_grant_table <- function(records, cohort) {
  # One row per reported funding event. EC amounts belong to the participant,
  # ANR to an eligible partner, Germany to a funding reference and UKRI to a lead.
  ec <- records$europe$eu |>
    filter(reason == "In scope") |>
    transmute(
      month,
      source = "CORDIS",
      country,
      amount_eur = netEcContribution,
      institution = name,
      event_date = ecSignatureDate,
      basis = "EC signature",
      sector = activityType,
      horizon_health = health,
      project_id = projectID,
      org_id = organisationID,
      reference = as.character(order),
      role,
      programme = "Horizon Europe",
      status = project_status,
      eu_cohort = organisationID %in% cohort$organisationID,
      reference_institute = cohort$institution[match(organisationID, cohort$organisationID)],
      url = paste0("https://cordis.europa.eu/project/id/", projectID)
    )
  uk <- records$europe$uk |>
    filter(reason == "In scope") |>
    transmute(
      month,
      source = "UKRI",
      country = "UK",
      amount_gbp = totalGrantValue,
      institution = leadOrgName,
      event_date = startDate,
      basis = "UK grant start",
      sector = type,
      project_id = financeAwardId,
      org_id = leadOrgId,
      reference = grantRefNumber,
      role = "Lead",
      programme = code,
      status = projectStatus,
      funder = fundingOrgName,
      url
    )
  de <- records$health$de_grants |>
    filter(reason == "In scope") |>
    transmute(
      month,
      source = "Foerderkatalog",
      country = "DE",
      amount_eur = eur,
      institution = recipient,
      event_date = start,
      basis = "Federal grant start",
      project_id = reference,
      role = "Recipient",
      reference = code,
      programme,
      funder = ministry,
      reference_institute = de_entities$label[match(id, de_entities$id)],
      url
    )
  fr <- records$health$fr_grants |>
    filter(reason == "In scope") |>
    transmute(
      month,
      source = "ANR",
      country = "FR",
      amount_eur = eur,
      institution = applicant,
      event_date = start,
      basis = "ANR partner start",
      project_id = project,
      org_id = rnsr,
      reference,
      role = "Partner",
      programme = "DGDS",
      inserm_link = inserm,
      status = flag,
      funder = "ANR",
      url
    )
  bind_rows(ec, uk, de, fr) |>
    arrange(desc(event_date), source, country, project_id, org_id, reference) |>
    mutate(month = data_month(month), event_date = data_date(event_date)) |>
    select(
      month,
      source,
      country,
      amount_eur,
      amount_gbp,
      institution,
      sector,
      horizon_health,
      event_date,
      basis,
      project_id,
      org_id,
      reference,
      role,
      programme,
      funder,
      reference_institute,
      inserm_link,
      status,
      url,
      eu_cohort
    )
}


# EU funding | distinct sources, units and reporting periods ---------------

# Start with every member. A recipient with no signatures in either window
# still belongs in the denominator. Never add zero-value rows to grant detail.
cohort_funding <- function(grants, cohort, cut) {
  latest <- first_day(cut)
  prior <- first_day(shift(cut, -12L))
  totals <- grants |>
    filter(source == "CORDIS", horizon_health, eu_cohort, !is.na(year_ended)) |>
    summarise(
      amount = round(sum(amount_eur[year_ended == latest]), 2),
      prior_amount = round(sum(amount_eur[year_ended == prior]), 2),
      .by = org_id
    )
  cohort |>
    left_join(totals, by = c("organisationID" = "org_id"), relationship = "one-to-one") |>
    transmute(
      country,
      period = cut,
      source = "CORDIS",
      series = "EU_HEALTH_347",
      measure = institution,
      detail = organisationID,
      sector = activityType,
      amount = coalesce(amount, 0),
      prior_amount = coalesce(prior_amount, 0),
      currency = "EUR",
      frequency = "Rolling year",
      basis = "EC signature",
      eligible = TRUE
    )
}

eu_funding_table <- function(records, grants, cohort) {
  # Keep native periods and local currencies. Values belong to distinct series.
  # The 27 member states are individual rows. Area totals are intentionally excluded.
  dictionary <- programme_dictionary()
  national_status <- bind_rows(
    records$states$agencies$status,
    tibble(country = c("DE", "FR"), checked = records$health$checked, loaded = TRUE, message = "")
  )
  national_history <- national_totals(records, dictionary)
  labels <- c(
    INST = "Institutional funding",
    PRJ = "Project funding",
    TOTAL = "All sources",
    P2 = "Intermediate consumption",
    P51G = "Gross fixed capital formation",
    TE = "Total expenditure",
    CAP = "Capital expenditure",
    CAP_INSTRM = "Instruments and equipment",
    GOV = "Government source",
    GOV_GUF = "General university funds",
    GOV_DIR = "Direct government funding",
    ROW_EC = "European Commission",
    GOV_CTL = "Central government",
    GOV_REG = "Regional government",
    GOV_NPI = "Government-controlled non-profits",
    HEST_UNIHOS = "University hospitals",
    HEST_UNIRI = "University research institutes",
    FORD1 = "Natural sciences",
    FORD3 = "Medical and health sciences",
    NABS07 = "Health objective",
    NABS123 = "Medical sciences in general university funds",
    NABS133 = "Medical sciences in other general knowledge"
  )
  family <- c(
    rd_e_gerdfund = "R&D by funding source",
    gba_nabsfin07 = "R&D budget by objective",
    rd_e_gerdsc = "R&D by field",
    rd_e_gerdcost = "R&D by cost",
    rd_e_gerdins = "R&D by institution",
    gba_fundmod = "R&D budget by funding mode",
    gov_10a_exp = "Government health R&D"
  )
  e <- bind_rows(
    records$states$long,
    records$health$gbard |>
      filter(country %in% names(eu27)) |>
      transmute(
        dataset = "gba_nabsfin07",
        country,
        year,
        sector = "GBARD",
        detail = objective,
        eur,
        flag,
        updated
      )
  ) |>
    transmute(
      country,
      period = as.character(year),
      source = "Eurostat",
      series = dataset,
      measure = if_else(
        detail == "TOTAL" & sector == "GBARD",
        "All R&D budgets",
        unname(labels[detail])
      ),
      amount = eur,
      currency = "EUR",
      frequency = "Annual",
      basis = unname(family[dataset]),
      sector,
      detail,
      flag,
      updated,
      eligible = is.finite(eur)
    )
  stopif(
    anyNA(e$measure) || anyNA(e$basis),
    "New Eurostat indicator. Assign its label before release."
  )
  # Compare nominal national health R&D budgets only across consecutive years.
  # A missing year must stay blank. Retain the original Eurostat flags.
  prior_budgets <- e |>
    filter(series == "gba_nabsfin07", detail == "NABS07", eligible) |>
    transmute(
      country,
      series,
      detail,
      period = as.character(as.integer(period) + 1L),
      prior_amount = amount
    )
  e <- e |>
    left_join(
      prior_budgets,
      by = c("country", "series", "detail", "period"),
      relationship = "many-to-one"
    )
  n <- dictionary |>
    left_join(national_history, by = c("country", "series"), relationship = "one-to-many") |>
    left_join(national_status, by = "country", relationship = "many-to-one") |>
    transmute(
      country,
      period,
      source,
      series,
      measure = label,
      amount = value,
      currency,
      frequency,
      basis,
      detail = scope,
      national_headline = primary,
      eligible = coalesce(eligible, FALSE),
      flag = case_when(
        !loaded ~ message,
        is.na(period) ~ "No available release",
        series == "CY_RIF" & eligible ~ "Partial index",
        series == "RO_PCE" ~ "Call limit",
        TRUE ~ comment
      ),
      records,
      reported
    )
  c <- cohesion_totals(records$states$cohesion, records$end) |>
    select(
      country,
      period,
      plan,
      eu_plan,
      selected,
      declared,
      fixed_selected,
      fixed_declared,
      older,
      under_review
    ) |>
    pivot_longer(
      c(plan, eu_plan, selected, declared, fixed_selected, fixed_declared),
      names_to = "detail",
      values_to = "amount"
    ) |>
    transmute(
      country,
      period,
      source = "DG REGIO",
      series = "3git-md5z",
      measure = recode(
        detail,
        plan = "Planned cost",
        selected = "Selected cost",
        declared = "Declared spending",
        eu_plan = "Planned EU contribution",
        fixed_selected = "Fixed assets in selected cost",
        fixed_declared = "Fixed assets in declared spending"
      ),
      amount,
      currency = "EUR",
      frequency = "Reporting cycle",
      basis = "Cumulative eligible cost",
      detail,
      flag = paste0(if_else(older > 0, "B", ""), if_else(under_review > 0, "R", "")),
      eligible = is.finite(amount)
    )
  de <- records$health$de_budget |>
    pivot_longer(c(federal, states), names_to = "detail", values_to = "amount") |>
    transmute(
      country = "DE",
      period = as.character(year),
      source = "BMFTR",
      series = paste0("DE_", id),
      measure = reported_name,
      amount,
      currency = "EUR",
      frequency = "Annual",
      basis = if_else(basis == "SOLL", "Plan", "Actual"),
      detail,
      eligible = is.finite(amount),
      updated
    )
  # Reuse the operator subsidy rows. France publishes both years in one table.
  report_year <- as.integer(substr(records$end, 1, 4))
  fr <- map_dfr(c("lfi", "plf"), function(k) {
    proposed <- k == "plf" && isTRUE(records$forward$fr)
    records$health$fr_subsidies |>
      transmute(
        country = "FR",
        period = as.character(.data[[paste0(k, "_year")]]),
        source = "Direction du Budget",
        series = paste("FR", id, programme, sep = "_"),
        measure = operator,
        amount = .data[[paste0(k, "_eur")]],
        currency = "EUR",
        frequency = "Annual",
        basis = if (k == "lfi") "Initial law" else "Proposed budget",
        detail = category,
        forward_budget = proposed,
        budget_feed = if (proposed) "FR" else NA_character_,
        prior_basis = if (proposed) "Initial law" else NA_character_,
        prior_amount = if (proposed) lfi_eur else NA_real_,
        source_url = if (proposed) records$health$fr_budget_site else NA_character_,
        prior_url = source_url,
        budget_checked = if (proposed) as.character(records$asof) else NA_character_,
        flag = case_when(
          proposed & plf_year < report_year ~ "Stale French proposal.",
          proposed & plf_year > report_year + 1L ~ "Outside report horizon.",
          proposed & plf_year == report_year ~ "Next fiscal year unverified. Showing current year.",
          TRUE ~ NA_character_
        ),
        eligible = is.finite(amount) &
          (!proposed | between(plf_year, report_year, report_year + 1L))
      )
  })
  # These budget schedules are different views. Exclude the payment subtotal.
  assets <- records$health$fr_initial |>
    transmute(
      country = "FR",
      period = as.character(year),
      source = "Direction du Budget",
      series = paste0("FR_", id, "_BI"),
      measure = id,
      amount = investment_eur,
      currency = "EUR",
      frequency = "Annual",
      basis = "Initial budget",
      detail = "Planned investment",
      eligible = is.finite(amount)
    )
  pay <- records$health$fr_payment |>
    filter(category != "Total planned payment credits") |>
    transmute(
      country = "FR",
      period = as.character(year),
      source = "Direction du Budget",
      series = paste0("FR_", id, "_CP"),
      measure = id,
      amount = eur,
      currency = "EUR",
      frequency = "Annual",
      basis = "Planned payment credits",
      detail = category,
      eligible = is.finite(amount)
    )
  institutions <- cohort_funding(grants, cohort, records$europe$cut) |>
    mutate(updated = records$europe$cordis$archive_date)
  bind_rows(e, n, c, de, fr, assets, pay, institutions, records$forward$rows) |>
    mutate(
      country_name = unname(eu27[country]),
      updated = data_date(updated),
      forward_budget = coalesce(forward_budget, FALSE),
      budget_checked = data_date(budget_checked),
      amount_yoy = if_else(prior_amount > 0, amount / prior_amount - 1, NA_real_),
      increased = as.integer(amount > prior_amount),
      national_headline = coalesce(national_headline, FALSE),
      category = case_when(
        forward_budget & country != "FR" ~ "Forward budget",
        series == "EU_HEALTH_347" ~ "Horizon Health cohort",
        series %in% dictionary$series ~ "National series",
        source == "Eurostat" ~ "Eurostat",
        source == "DG REGIO" ~ "Cohesion",
        TRUE ~ "Institute budget"
      )
    ) |>
    select(
      country,
      period,
      category,
      series,
      amount,
      currency,
      measure,
      source,
      frequency,
      basis,
      sector,
      detail,
      eligible,
      national_headline,
      flag,
      records,
      reported,
      country_name,
      updated,
      prior_amount,
      amount_yoy,
      increased,
      forward_budget,
      budget_feed,
      prior_basis,
      budget_checked,
      source_url,
      prior_url
    ) |>
    arrange(country, desc(period), source, series, sector, detail)
}


# Validate dimensions, unique IDs, currencies and monthly totals -----------

check_data_tables <- function(a, records) {
  stopif(!identical(names(a), names(data_names)), "Source table contract changed.")
  for (nm in names(a)) {
    x <- a[[nm]]
    stopif(
      !nrow(x) || nrow(x) >= 1048576L || anyDuplicated(tolower(names(x))) > 0,
      "Review size or headers on ",
      nm
    )
    if ("month" %in% names(x)) {
      stopif(anyNA(x$month) || !inherits(x$month, "Date"), "Missing observation month on ", nm)
    }
  }
  check_unique(a$PubMed, "pmid")
  check_unique(a$NIH, "appl_id")
  check_unique(a$NSF, "award_id")
  check_unique(a$Contracts, c("award_key", "modification", "action_date"))
  us <- a[["US monthly"]]
  check_unique(us, "month")
  x <- a[["European grants"]]
  p <- a[["EU funding"]]
  check_unique(filter(x, source == "CORDIS"), c("project_id", "org_id", "reference"))
  check_unique(filter(x, source %in% c("UKRI", "Foerderkatalog")), c("source", "project_id"))
  check_unique(filter(x, source == "ANR"), "reference")
  stopif(
    any(is.na(x$amount_eur) == is.na(x$amount_gbp)) ||
      any((x$source == "UKRI") != is.finite(x$amount_gbp)),
    "Review European grant currencies."
  )
  stopif(
    !setequal(p$country, names(eu27)) ||
      !all(programme_dictionary()$series %in% p$series) ||
      !setequal(p$country[p$national_headline], names(eu27)) ||
      any(p$eligible & !is.finite(p$amount)),
    "EU funding coverage is incomplete."
  )
  stopif(
    anyDuplicated(p[c("country", "period", "source", "series", "sector", "detail", "basis")]) > 0,
    "Duplicate EU funding observation."
  )
  budget <- filter(p, forward_budget)
  stopif(
    anyNA(budget[c("budget_feed", "budget_checked", "basis", "prior_basis")]) ||
      any(
        budget$eligible &
          (!is.finite(budget$prior_amount) |
            !startsWith(budget$source_url, "https://") |
            !startsWith(budget$prior_url, "https://"))
      ) ||
      any(!budget$eligible & (is.na(budget$flag) | budget$flag == "")),
    "Review forward budget pairs and sources."
  )
  # Reconcile the two completed years to raw allocations by signature month,
  # independent of the Excel year labels and the user's visible month range.
  members <- filter(p, series == "EU_HEALTH_347")
  check_unique(members, "detail")
  cut <- records$europe$cut
  eligible_health <- records$europe$eu |>
    filter(reason == "In scope", health, organisationID %in% members$detail)
  check_year <- function(end, values) {
    rows <- filter(eligible_health, month %in% months_to(end, 12L))
    stopif(
      any(!is.finite(values)) || abs(sum(rows$netEcContribution) - sum(values)) > 0.015,
      "Cohort commitments do not match CORDIS for the year ending ",
      end
    )
  }
  stopif(
    nrow(members) != 347L ||
      anyNA(members$increased) ||
      any(members$increased != (members$amount > members$prior_amount)),
    "Check the fixed Horizon Health cohort denominator and growth flags."
  )
  check_year(cut, members$amount)
  check_year(shift(cut, -12L), members$prior_amount)
  stopif(
    nrow(us) != 38L ||
      anyNA(us[c(
        "nih_net_outlays_usd",
        "pubmed_entries",
        "nsf_awards",
        "contract_actions",
        "contract_obligations_usd"
      )]),
    "Missing monthly source totals."
  )
  stopif(
    nrow(a$PubMed) != nrow(records$papers) ||
      anyNA(a$PubMed$search_ids) ||
      !setequal(a$PubMed$pmid, records$papers$pmid),
    "Check PMID consolidation."
  )
  stopif(
    any(!is.na(a$NIH$technology) != (a$NIH$activity == "S10")) ||
      any(!is.finite(a$NIH$award_usd)),
    "Check NIH award fields."
  )
  # Check each derived chart series against detail, including explicit zero months.
  totals <- function(data, key, value, expected) {
    amounts <- tapply(value, data$month, sum)
    actual <- unname(amounts[as.character(us$month)])
    actual[!as.character(us$month) %in% names(amounts)] <- 0
    stopif(
      any(!data$month %in% us$month) ||
        anyNA(actual) ||
        anyNA(expected) ||
        any(abs(actual - expected) > 0.015),
      "Monthly check failed for ",
      key
    )
  }
  new <- a$NIH |> filter(type == "1", mechanism == "RP")
  totals(new, "New projects", rep(1, nrow(new)), us$nih_new_project_count)
  totals(new, "New project value", new$award_usd, us$nih_new_project_usd)
  totals(a$NIH, "All grants", a$NIH$award_usd, us$nih_awards_usd)
  totals(a$PubMed, "PubMed", as.integer(a$PubMed$in_panel), us$pubmed_panel_count)
  totals(a$NSF, "NSF", rep(1, nrow(a$NSF)), us$nsf_awards)
  totals(a$Contracts, "Contracts", a$Contracts$obligation_usd, us$contract_obligations_usd)
  totals(a$Contracts, "Contract actions", rep(1, nrow(a$Contracts)), us$contract_actions)

  grants <- list(
    CORDIS = records$europe$eu,
    UKRI = records$europe$uk,
    Foerderkatalog = records$health$de_grants,
    ANR = records$health$fr_grants
  )
  iwalk(grants, function(raw, key) {
    eligible <- filter(raw, reason == "In scope")
    amount <- switch(
      key,
      CORDIS = eligible$netEcContribution,
      UKRI = eligible$totalGrantValue,
      eligible$eur
    )
    target <- tibble(month = data_month(eligible$month), amount) |>
      summarise(total = sum(amount), .by = month) |>
      arrange(month)
    actual <- x |>
      filter(source == key) |>
      summarise(total = sum(coalesce(amount_eur, amount_gbp)), .by = month) |>
      arrange(month)
    stopif(
      !identical(target$month, actual$month) ||
        any(abs(target$total - actual$total) > .015) ||
        !all(ym(target$month) %in% records$europe$months),
      "Monthly check failed for ",
      key
    )
  })
  invisible(TRUE)
}

check_excel_months <- function(n) {
  stopif(
    !is.null(n) &&
      (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 1 || n > 48 || n != as.integer(n)),
    "Use NULL for all available history or choose 1 to 48 whole months for Excel."
  )
}

excel_window <- function(tables, end, eu_end, excel_months = NULL) {
  check_excel_months(excel_months)
  if (is.null(excel_months)) {
    return(tables)
  }
  imap(tables, function(t, k) {
    if (!"month" %in% names(t)) {
      return(t)
    }
    last <- if (k == "European grants") eu_end else end
    start <- first_day(shift(last, 1L - as.integer(excel_months)))
    out <- filter(t, month >= start)
    if ("year_ended" %in% names(out) && excel_months < 24L) {
      if (excel_months < 12L) {
        out$year_ended[] <- as.Date(NA)
      } else {
        out$year_ended[out$year_ended < first_day(last)] <- as.Date(NA)
      }
    }
    out
  })
}

# Excel styles, filters and column types -----------------------------------

# A small openxlsx skeleton supplies the native tables, styles and panes.
# Only the rows are streamed. This avoids building millions of cell objects
# in R, with the same output on Windows and macOS.
data_kind <- function(x, key) {
  if (key %in% c("month", "year_ended", "prior_year_month")) {
    return("month")
  }
  if (endsWith(key, "_yoy")) {
    return("percent")
  }
  if (inherits(x, "Date")) {
    return("date")
  }
  if (is.logical(x)) {
    return("flag")
  }
  if (is.character(x)) {
    return(if (key %in% c("pmid", "appl_id", "award_id", "source", "department")) "id" else "text")
  }
  if (is.numeric(x)) {
    if (key == "fy") {
      return("year")
    }
    if (grepl("_usd$|_eur$|_gbp$|^(prior_)?amount$", key)) {
      return("money")
    }
    return("integer")
  }
  stop("Unexpected field type in ", key)
}

data_width <- function(key, kind) {
  size <- c(
    grant_mentions = 35,
    platform_owners = 24,
    month = 14,
    pmid = 15,
    appl_id = 16,
    in_panel = 14,
    topics = 34,
    named = 28,
    named_tickers = 19,
    watch_tickers = 22,
    workflows = 25,
    title = 61,
    journal = 35,
    first_author = 24,
    first_affiliation = 55,
    grant_ids = 40,
    matched_cores = 35,
    grant_agencies = 33,
    mesh = 46,
    doi = 37,
    types = 32,
    url = 45,
    project = 23,
    core = 18,
    org = 43,
    org_id = 20,
    institute = 14,
    org_class = 34,
    activity = 13,
    mechanism = 15,
    technology = 28,
    platform = 25,
    opportunity = 23,
    pi_ids = 25,
    org_type = 13,
    country = 16,
    award_id = 22,
    program = 34,
    transaction = 25,
    recipient = 38,
    supplier = 22,
    description = 53,
    award_key = 48,
    award_type = 24,
    uei = 19,
    department = 17,
    source = 23,
    institution = 45,
    project_id = 24,
    reference = 22,
    programme = 27,
    status = 21,
    funder = 27,
    reference_institute = 30,
    series = 20,
    measure = 48,
    basis = 30,
    prior_basis = 28,
    source_url = 52,
    prior_url = 52,
    sector = 26,
    detail = 25,
    country_name = 19,
    funding = 33,
    agency = 42,
    corrections = 25,
    category = 22,
    flag = 25,
    frequency = 20,
    search_ids = 18,
    issue_date = 17
  )
  n <- if (key %in% names(size)) {
    unname(size[key])
  } else {
    switch(kind, date = 16, flag = 13, money = 21, integer = 13, year = 10, 17)
  }
  max(n, nchar(key) + 6L)
}

data_skeleton <- function(tables, folder) {
  w <- createWorkbook(creator = "Monthly Academic and Government Monitor", title = "Monitor data")
  modifyBaseFont(w, fontName = "Calibri", fontSize = 11, fontColour = "#203341")
  palette <- c("#114663", "#114663", "#114663", "#114663", "#114663", "#14635D", "#14635D")
  styles <- list(
    month = createStyle(
      numFmt = "mmm yyyy",
      fontColour = "#164866",
      halign = "center",
      valign = "center"
    ),
    date = createStyle(numFmt = "yyyy-mm-dd", halign = "center", valign = "center"),
    text = createStyle(valign = "center", halign = "left", indent = 1),
    id = createStyle(
      fontColour = "#164866",
      valign = "center",
      textDecoration = "bold",
      halign = "left",
      indent = 1
    ),
    flag = createStyle(halign = "center", valign = "center"),
    integer = createStyle(numFmt = "#,##0", halign = "right", valign = "center", indent = 1),
    percent = createStyle(
      numFmt = "0.0%;[Red](0.0%);0.0%",
      halign = "right",
      valign = "center",
      indent = 1
    ),
    year = createStyle(numFmt = "0", halign = "center", valign = "center"),
    money = createStyle(
      numFmt = '#,##0.00;[Red](#,##0.00);0.00',
      fontColour = "#103E60",
      valign = "center",
      halign = "right",
      indent = 1
    )
  )
  for (i in seq_along(tables)) {
    tab <- names(tables)[i]
    x <- tables[[i]]
    k <- names(x)
    kind <- map2_chr(x, k, data_kind)
    widths <- map2_dbl(k, kind, data_width)
    headstyle <- createStyle(
      textDecoration = "bold",
      fontColour = "#FFFFFF",
      fontSize = 11,
      fgFill = palette[i],
      valign = "center",
      halign = "left",
      indent = 1
    )
    addWorksheet(
      w,
      tab,
      gridLines = FALSE,
      zoom = 85,
      tabColour = palette[i],
      orientation = "landscape"
    )
    # A single blank styled row is replaced by the actual typed data.
    example <- as.data.frame(as.list(setNames(rep(NA_character_, length(k)), k)))
    writeDataTable(
      w,
      tab,
      example,
      tableName = data_names[[tab]],
      tableStyle = "TableStyleLight2",
      withFilter = TRUE,
      headerStyle = headstyle,
      bandedRows = TRUE,
      keepNA = FALSE
    )
    setColWidths(w, tab, seq_along(k), widths)
    setRowHeights(w, tab, 1, 29)
    freezePane(w, tab, firstActiveRow = 2, firstActiveCol = if (tab == "US monthly") 2 else 3)
    for (v in unique(kind)) {
      addStyle(w, tab, styles[[v]], rows = 2, cols = which(kind == v), gridExpand = TRUE)
    }
  }
  template <- tempfile(fileext = ".xlsx")
  on.exit(unlink(template))
  saveWorkbook(w, template, overwrite = TRUE)
  unzip(template, exdir = folder)
}

# Write large sheets in batches to limit memory use ------------------------

# Inline strings keep identifiers (including leading zeros) as text. Imported
# labels never become Excel formulas, even if they start with =, +, - or @.
safe_excel_text <- function(v) {
  v <- enc2utf8(v)
  if (anyNA(v)) {
    stop("Missing text must be emitted as an empty cell.")
  }
  v <- stringi::stri_replace_all_regex(
    v,
    "[\u0001-\u0008\u000B\u000C\u000E-\u001F\uFFFE\uFFFF]",
    " "
  )
  # Escape literal XML-escape tokens so Excel displays the original text.
  v <- stringi::stri_replace_all_regex(v, "_([xX][0-9a-fA-F]{4}_)", "_x005F_$1")
  v <- stringi::stri_replace_all_fixed(
    v,
    c("&", "<", ">"),
    c("&amp;", "&lt;", "&gt;"),
    vectorize_all = FALSE
  )
  v
}

excel_cell_values <- function(x) {
  if (is.character(x)) {
    take <- which(!is.na(x) & nzchar(x))
    out <- rep("", length(x))
    if (length(take)) {
      v <- x[take]
      long <- which(nchar(v, type = "bytes") > 32767L)
      if (length(long)) {
        stopif(
          any(
            nchar(v[long]) + stringi::stri_count_regex(v[long], "[\\x{10000}-\\x{10FFFF}]") > 32767L
          ),
          "A source value exceeds Excel's cell length. No value has been truncated."
        )
      }
      keep <- stringi::stri_detect_regex(v, "^\\s|\\s$")
      out[take] <- paste0(
        ' t="inlineStr"><is><t',
        ifelse(keep, ' xml:space="preserve"', ''),
        '>',
        safe_excel_text(v),
        '</t></is></c>'
      )
    }
    return(out)
  }
  if (inherits(x, "Date")) {
    x <- as.integer(x) + 25569L
  }
  if (is.logical(x)) {
    return(ifelse(is.na(x), "", ifelse(x, ' t="b"><v>1</v></c>', ' t="b"><v>0</v></c>')))
  }
  stopif(any(is.infinite(x) | is.nan(x)), "Nonfinite numeric data. Review the source.")
  out <- rep("", length(x))
  take <- which(!is.na(x))
  if (length(take)) {
    v <- x[take]
    vals <- if (is.integer(v) || all(v == trunc(v))) as.character(v) else sprintf("%.15g", v)
    out[take] <- paste0("><v>", vals, "</v></c>")
  }
  out
}

stream_cells <- function(file, x, styles, top, base, batch = 6000L) {
  cc <- file(file, open = "wb")
  on.exit(close(cc))
  emit <- function(y) writeBin(charToRaw(enc2utf8(y)), cc)
  emit(top)
  if (!nrow(x)) {
    emit('<row r="2"/>')
    emit(base)
    return(invisible(NULL))
  }
  cols <- int2col(seq_along(x))
  starts <- paste0('<c r="', cols)
  mid <- paste0('" s="', styles, '"')
  for (i in seq.int(1L, nrow(x), by = batch)) {
    ix <- seq.int(i, min(i + batch - 1L, nrow(x)))
    rn <- as.character(ix + 1L)
    cells <- lapply(seq_along(x), function(j) {
      content <- excel_cell_values(x[[j]][ix])
      v <- paste0(starts[j], rn, mid[j], content)
      v[!nzchar(content)] <- ""
      v
    })
    rows <- do.call(paste0, c(list('<row r="', rn, '">'), cells, list('</row>')))
    emit(paste0(rows, collapse = ""))
  }
  emit(base)
}

expand_table <- function(root, i, x, name) {
  file <- file.path(root, "xl", "worksheets", paste0("sheet", i, ".xml"))
  relpath <- file.path(dirname(file), "_rels", paste0(basename(file), ".rels"))
  rp <- read_xml(relpath)
  rels <- xml_children(rp)
  xml_remove(rels[grepl("/(drawing|vmlDrawing)$", xml_attr(rels, "Type"))])
  tableRel <- xml_find_first(rp, "//*[local-name()='Relationship' and contains(@Type,'/table')]")
  fn <- file.path(root, "xl", "tables", basename(xml_attr(tableRel, "Target")))
  write_xml(rp, relpath, options = "as_xml")
  doc <- read_xml(file)
  size <- paste0("A1:", int2col(ncol(x)), max(2L, nrow(x) + 1L))
  change <- function(q, xpath, key, val) xml_set_attr(xml_find_first(q, xpath), key, val)
  change(doc, "//*[local-name()='dimension']", "ref", size)
  change(doc, "//*[local-name()='sheetFormatPr']", "defaultRowHeight", "20")
  row <- xml_find_first(doc, "//*[local-name()='row' and @r='2']")
  st <- xml_attr(xml_children(row), "s")
  stopif(length(st) != ncol(x) || anyNA(st), "Broken template styles in ", name)
  xml_remove(row)
  parts <- strsplit(as.character(doc, options = "as_xml"), "</sheetData>", fixed = TRUE)[[1]]
  stopif(length(parts) != 2, "Invalid sheet body in ", name)
  t <- read_xml(fn)
  stopif(
    !identical(xml_attr(xml_find_all(t, "//*[local-name()='tableColumn']"), "name"), names(x)),
    "Column names changed in ",
    name
  )
  xml_set_attr(xml_root(t), "ref", size)
  xml_set_attr(xml_root(t), "name", name)
  xml_set_attr(xml_root(t), "displayName", name)
  change(t, "//*[local-name()='autoFilter']", "ref", size)
  write_xml(t, fn, options = "as_xml")
  stream_cells(file, x, st, parts[1], paste0("</sheetData>", parts[2]))
}

write_data_book <- function(tables, path) {
  old_options <- options(OutDec = ".", scipen = 0)
  on.exit(options(old_options), add = TRUE)
  stopif(
    !identical(names(tables), names(data_names)),
    "The full workbook requires all seven source tables."
  )
  root <- mkdir(tempfile())
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  data_skeleton(tables, root)
  for (i in seq_along(tables)) {
    message(
      "    ",
      names(tables)[i],
      "  ",
      format(nrow(tables[[i]]), big.mark = ",", trim = TRUE),
      " rows"
    )
    expand_table(root, i, tables[[i]], unname(data_names[i]))
  }
  path <- file.path(normalizePath(mkdir(dirname(path)), mustWork = TRUE), basename(path))
  zip::zipr(
    path,
    files = list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE),
    root = root,
    mode = "mirror",
    include_directories = FALSE,
    compression_level = 6
  )
  files <- unzip(path, list = TRUE)$Name
  stopif(
    sum(grepl("^xl/tables/table[0-9]+[.]xml$", files)) != length(tables) ||
      any(grepl("^xl/(drawings|charts|externalLinks)/", files)),
    "Unexpected workbook parts."
  )
  invisible(path)
}


save_excel <- function(tables, path) {
  message("Writing one workbook with seven Excel tables")
  replace_file(path, function(pending) {
    write_data_book(tables, pending)
    stopif(
      !identical(readxl::excel_sheets(pending), names(tables)),
      "Workbook tabs failed validation."
    )
  })
  message("Saved ", normalizePath(path, winslash = "/"))
}
