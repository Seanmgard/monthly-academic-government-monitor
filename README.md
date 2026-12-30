# Monthly Academic & Government Monitor

**One RStudio run produces one Excel workbook with seven filterable tables.** The first run uses the saved November 2026 records. The full example has 347,196 rows.

[Download the RStudio project](https://github.com/Seanmgard/monthly-academic-government-monitor/archive/refs/heads/main.zip) · [Download the Excel example](https://github.com/Seanmgard/monthly-academic-government-monitor/raw/refs/heads/main/releases/Monitor_Data.xlsx)

## Run it

1. Extract the project and open **Monitor.Rproj** in RStudio with R 4.3 or newer.
2. Open **[run_monitor.R](run_monitor.R)**. Set `report_month` to a completed month such as `"2026-11"`. Use `"latest"` to select the previous calendar month automatically.
3. Close the generated workbook if it is open, then click **Source**. Missing packages install from CRAN. The file is **`output/Current/Monitor_Data.xlsx`**. The same seven tables are available as `monitor` in RStudio.

| Setting | Default | What it does |
|---|---|---|
| `report_month` | `"2026-11"` | Uses a saved month when available. New months trigger a live pull. Wait for Treasury to publish that month's statement. |
| `months_to_export` | `NULL` | Keeps 38 US months and 48 European grant months. Set to 12 or 24 for a shorter workbook. The full EU funding history stays available. |
| `refresh` | `FALSE` | Set to `TRUE` for a fresh pull of the entire history, including revisions. Change back to `FALSE` for routine updates. |

For repeat use, keep your charts in a separate Excel file. Choose **Data → Get Data → From File → From Excel Workbook**, select the generated file and import the tables you need. Click **Refresh All** after each R run. The script replaces the generated workbook, including any manual edits inside it.

## Build the charts

Use **US monthly** (`tblUSMonthly`) for the first six comparisons below. Sort `month` oldest to newest and filter to the latest 12 rows. Each monthly pair compares the same calendar month one year apart. Only the fields ending in `_ttm_yoy` show growth in rolling 12-month totals.

| Chart | Current series | Comparison series |
|---|---|---|
| NIH funding growth | `nih_outlays_ttm_yoy` | `nih_awards_ttm_yoy` |
| NIH cash outlays | `nih_net_outlays_usd` | `prior_outlays_usd` |
| New NIH research projects | `nih_new_project_count` | `prior_new_project_count` |
| NSF awards | `nsf_awards` | `prior_nsf_awards` |
| HHS and VA lab contracts | `contract_obligations_usd` | `prior_contract_obligations_usd` |
| Screened PubMed articles | `pubmed_panel_count` | `prior_pubmed_panel_count` |

Amounts are in whole currency units. Use the full workbook or at least 24 months to build two-year comparisons from detail. The `year_ended` field labels the two latest complete 12-month windows. Filter out blanks and place that field in PivotTable columns.

| Chart | Excel table and filters | PivotTable rows and values |
|---|---|---|
| S10 instrument funding | NIH · `tblNIH` · `activity = S10` | Group by `technology`, sum `award_usd`. |
| Horizon Health | European grants · `tblEuropeanGrants` · `source = CORDIS`, `horizon_health = TRUE` | Group by `country`, sum `amount_eur`. Use the largest six countries in the latest year. |
| Horizon Health cohort | EU funding · `tblEUFunding` · `series = EU_HEALTH_347` | Sum `amount` and `prior_amount`. Average `increased` and format as a percentage for the share of recipients with higher commitments. |
| Government health R&D budgets | EU funding · `series = gba_nabsfin07`, `detail = NABS07`, `eligible = TRUE` | Use one common calendar year in `period`. Group by `country_name` and compare `amount` with `prior_amount`. Inspect `flag` for provisional or estimated figures. |
| National vs. Horizon Health growth | EU funding · `tblEUFunding` · `eligible = TRUE` · series DE_FK, FR_ANR, ES_AES, AT_FWF | Group by `country` and `period`. Divide latest `amount` by the prior year's amount and subtract 1. Compare with Horizon Health growth for the same countries and year ends. |

**Mentions and award detail**

- **PubMed** (`tblPubMed`) contains one row per PMID. Filter `in_panel = TRUE`, then filter `search_ids` for a single ID such as S06. Count `pmid` by `year_ended`. [Monitor_inputs.xlsx](inputs/Monitor_inputs.xlsx) maps searches to topics and tickers. Multiple matches can belong to one paper.
- **NIH** contains one eligible parent notice per `appl_id`, dated by award notice. Filter `type = 1` and `mechanism = RP` for new research projects. To reproduce grant mentions, filter `platform_owners` or `grant_mentions` and use `fy` as columns. Count application IDs and sum `award_usd` once per ID. Amounts cover the entire award. The final fiscal year can be partial.
- **NSF** (`tblNSF`) contains one ID per award. Its obligation field is cumulative. **Contracts** (`tblContracts`) contains signed procurement actions, including negative adjustments.

## Read the European data

**EU grants.** The EU27 total includes every qualifying higher education or research organization. CORDIS records positive net allocations to each participant on the EC signature date. Health uses legal basis `HORIZON.2.1` and its subcodes. A commitment can support several years of research. Its signature date does not tell us when a lab will buy equipment.

**Institutional coverage.** [EU27_institutions.csv](inputs/EU27_institutions.csv) fixes membership by CORDIS participant ID. Each recipient had positive Health commitments in both October 2022–September 2023 and October 2023–September 2024. The two EUR fields show its qualifying amounts. The 347 recipients span 25 countries. Bulgaria and Malta remain in the EU27 totals. Monthly runs read this file even when using cached grant data. To reproduce it, run `derive_eu_cohort(readRDS("snapshot/2026-11/source_tables.rds")$europe$eu)` after sourcing `R/sources.R` and `R/europe.R`. Avoid using the selection years to assess subsequent growth.

- In **European grants**, add `eu_cohort = TRUE` to the two Horizon Health filters for individual awards. The flag identifies membership across CORDIS programmes. Leave it unfiltered for EU27 totals.
- In **EU funding**, `EU_HEALTH_347` has one row per member, including those receiving zero in both years. `measure` gives the name and `detail` gives the participant ID. The two 12-month windows end one year apart. `period` shows the latest end month, two months behind the report. A shorter Excel export preserves the full comparison.
- Both the cohort and the annual NABS07 series have `prior_amount`, `amount_yoy` and `increased`. A move from zero to positive counts as an increase. Growth rates are blank for zero or missing bases. Missing prior years stay blank. Calculate aggregate growth as the ratio of the two sums less one. Filter to one series and period first.

**Domestic coverage.** [Eurostat health R&D budgets](https://ec.europa.eu/eurostat/databrowser/view/gba_nabsfin07/default/table?lang=en) cover government allocations across recipients in each country. General university funding and other medical research can sit in separate objectives (`NABS123`, `NABS133`) with fewer reporting countries. For recorded government health R&D expenditure use `gov_10a_exp` and `detail = TE`. Its capital component is `P51G`. For more recent decisions, filter `category` to `National series` or `Institute budget` and check the [programme definitions](inputs/national_dictionary.csv), currency and budget stage. A proposal can change before enactment.

These sources can overlap. Keep appropriations, signed grants and expenditure separate. Annual releases can lag national headlines. The workbook does not track every ministry proposal or the entire healthcare budget, which also funds care delivery, staff and reimbursement.

## Edit NIH grant mentions

Open **NIH grant mentions** in [inputs/Monitor_inputs.xlsx](inputs/Monitor_inputs.xlsx). The 15 starting rules search NIH award titles and abstracts independently of the PubMed **Searches** and S10 **Platforms** sheets.

1. Edit an existing row or add a row below it. Choose **Yes** under **Enabled**, give it a unique **ID** and enter the **Mention** label you want to see in `grant_mentions`. Keep existing IDs stable.
2. Enter plain words or phrases in **Keywords**, separated by commas. Any one can match. The search ignores case and treats spaces and hyphens as separators. Set **Join words** to **Yes** to match both `NovaSeq X` and `NovaSeqX`.
3. For an ambiguous name, add comma-separated **Context** fragments. For example, the Revio rule requires a term such as PacBio or HiFi somewhere in the same grant. Leave this field blank to accept the keyword alone.
4. Use the same **Owner** for related products. Excel lists each owner once per grant in `platform_owners`. **Ticker** is an optional reference. For a general topic, leave both blank.

Save the inputs, close the generated workbook and source **run_monitor.R** with `refresh <- FALSE`. For a saved month, label edits and pausing a rule with **No** work offline. New matching rules or changed keywords can require a one-time NIH abstract download. The script reuses the local cache and keeps existing award amounts and dates. Grants without available abstracts use title text only and show `abstract_available = FALSE`. Refresh your Excel charts after the run.

## How the refresh works

- [R/sources.R](R/sources.R) handles packages, dates, refreshes and US data. A new month normally reuses matching US history, refreshes at least four months and reruns the PubMed search panel. Put your contact email in `NCBI_EMAIL` in your user-level `.Renviron` for live queries. `NCBI_API_KEY` is optional. Keep the local `cache/` private.
- [R/europe.R](R/europe.R) refreshes EU and UK grants through two months before the report month. National releases follow their own calendars. For regular Swedish API use, set `SWECRIS_TOKEN`. Three national sources in Bulgaria, Italy and Lithuania use the optional CRAN reader `pdftools`, installed automatically from binaries where supported on Windows and macOS. Unavailable national feeds have blank values and a reason in `flag`. Core feed failures leave the last workbook in place.
- [R/excel.R](R/excel.R) assembles the tables, checks keys and totals, then writes Excel. The script keeps award commitments, cash outlays, budgets and spending distinct. Separate currencies and funding sources before aggregating.

[Source register](docs/sources.csv) · [Domestic programme definitions](inputs/national_dictionary.csv) · [Source credits](docs/DATA_CREDITS.md)
