# Monthly Academic & Government Monitor

**One RStudio run produces one Excel workbook with seven filterable tables.** The published November 2026 workbook includes 69 forward budget comparisons across 15 EU countries. New installations start with an empty forward budget history.

[Download the RStudio project](https://github.com/Seanmgard/monthly-academic-government-monitor/archive/refs/heads/main.zip) · [Download the inputs workbook](https://github.com/Seanmgard/monthly-academic-government-monitor/raw/refs/heads/main/inputs/Monitor_inputs.xlsx) · [Download the Excel example](https://github.com/Seanmgard/monthly-academic-government-monitor/raw/refs/heads/main/releases/Monitor_Data.xlsx)

## Run it

1. Extract the project and open **Monitor.Rproj** in RStudio with R 4.2.3 or newer. On Windows with R 4.2, the script requests precompiled CRAN packages.
2. Open **[run_monitor.R](run_monitor.R)**. Set `report_month` to a completed month such as `"2026-11"`. Use `"latest"` to select the previous calendar month automatically.
3. Close the generated workbook if it is open, then click **Source**. Missing packages install from CRAN. The file is **`output/Current/Monitor_Data.xlsx`**. The same seven tables are available as `monitor` in RStudio.

| Setting | Default | What it does |
|---|---|---|
| `report_month` | `"2026-11"` | Uses a saved month when available. New months trigger a live pull. Wait for Treasury to publish that month's statement. |
| `months_to_export` | `NULL` | Keeps 38 US months and 48 European grant months. Set to 12 or 24 for a shorter workbook. The full EU funding history stays available. |
| `refresh` | `FALSE` | Set to `TRUE` to repull the regular data and its history. It leaves the annual budget switch unchanged. |
| `run_forward_budgets` | `FALSE` | Monthly runs reuse local comparisons in **EU funding**. To populate them, run once with `TRUE` and switch back to `FALSE`. |
| `use_work_proxy` | `FALSE` | Use `TRUE` to prompt in RStudio when no httr proxy is set. Both settings honor an existing httr proxy. |
| `check_treasury_only` | `FALSE` | Set to `TRUE` to test the live Treasury query once. The check skips the cache, all other sources and the Excel export. |

For repeat use, keep your charts in a separate Excel file. Choose **Data → Get Data → From File → From Excel Workbook**, select the generated file and import the tables you need. Click **Refresh All** after each R run. The script replaces the generated workbook, including any manual edits inside it.

## Check a work connection

[Download the Treasury connection test](https://github.com/Seanmgard/monthly-academic-government-monitor/archive/refs/heads/treasury-check.zip) with both switches already enabled. Extract it to a separate folder, open **Monitor.Rproj** and source **run_monitor.R**. This check leaves your existing workbook untouched.

All data downloads use `httr`, including Treasury, NIH RePORTER, PubMed, US contracts, NSF, European grants and annual budgets. Treasury requires no API key.

1. **If you already use a proxy script**, run your usual `httr::use_proxy(...)` and `httr::set_config(proxy_config)` in the same RStudio session before sourcing **run_monitor.R**. Leave `use_work_proxy <- FALSE` on the monthly version. The test version also reuses your current proxy and skips the prompts. Keep your work settings in your own session, outside the project.
2. **To test the connection**, set `check_treasury_only <- TRUE` or use the test download above. Click **Source**. Look for `using existing httr proxy` in the console if you ran a proxy script. A successful check returns 38 months from Treasury and writes no workbook or cache.
3. **To build Excel**, set `check_treasury_only <- FALSE` and source again. A saved month can finish without network access. Keep your edited **inputs/Monitor_inputs.xlsx** when updating the code.

If you prefer RStudio prompts, set `use_work_proxy <- TRUE` without a preconfigured proxy. The first download asks for the approved proxy address including port (for example `http://proxy.example.org:8080`), username and password. The prompts require `rstudioapi`. You can set `MONITOR_PROXY_URL` and `MONITOR_PROXY_USER` in your private user-level `.Renviron` to skip the first two prompts. Keep passwords out of files. Package installation uses R's own CRAN network settings.

If a request fails before a response arrives, the console shows the underlying **curl** message with credentials redacted. The old `HTTP 0` message meant there was no HTTP response. Check for internal details before sharing a log. A 407 indicates a proxy login issue. For certificate errors, ask IT to check R's trust settings for `api.fiscaldata.treasury.gov` on port 443. Keep certificate verification enabled.

For a live installation, the four R scripts and `inputs/Monitor_inputs.xlsx` are sufficient. Preserve the folder layout. If a previous run stopped at a missing budget file, keep `cache/`, select the same report month and leave `refresh`, `run_forward_budgets` and `check_treasury_only` set to `FALSE`. With unchanged inputs, the monitor can reuse the completed monthly download.

For an offline November 2026 run, keep `snapshot/2026-11/source_tables.rds` and its `SHA256` file, use the matching search definitions and leave the refresh, annual and connection checks off. The monitor downloads live monthly records if no matching saved data exists. Forward budgets use only your local budget history.

## One inputs workbook

[Monitor_inputs.xlsx](inputs/Monitor_inputs.xlsx) is the only file required in `inputs/`. The workflow reads the nine input tabs by name, in any order. Keep their names and the headers in **row 1**. Data starts in row 2. **Guide** and **Reserve** are optional. Extra tabs, including blank dividers such as **PRIMARY** and **SECONDARY**, are ignored. Save your changes before sourcing `run_monitor.R`.

Edit publication topics and tickers in **Searches**. Commas separate alternatives within a field. If **Also include** is populated, the article must also match at least one of those terms. **Search in** sets the PubMed field. For A08, R screens out thrombectomy, stent retriever and stroke papers when the keyword list includes Aperio. This avoids confusion between Leica's imaging products and a stroke device.

**NIH grant mentions** controls grant text searches. **Technology** and **Platforms** classify S10 titles. **Suppliers** maps contract names. **Forward Budgets** controls the annual checks. The three tables below supply the institutional and national series. **Reserve** is a reference list of inactive PubMed terms. The script ignores older CSV copies.

| Tab | Rows | Use |
|---|---:|---|
| Academic cohort | 50 | Matches NIH awards to institutions by organisation ID. `base_usd` records the FY2024 funding used to select the cohort. |
| EU27 institutions | 347 | Identifies recurring Horizon Health recipients by participant ID. You can edit display names while retaining the fixed membership. |
| National programmes | 38 | Maps domestic data series to their source, label, frequency and scope. Keep one primary series per country. New data feeds require matching R readers. |

The [source register](docs/sources.csv) is documentation. The workflow reads the workbook and uses the saved data in `snapshot/` or `cache/` when available.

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
| Forward national budgets | EU funding · `forward_budget = TRUE`, `eligible = TRUE` | Select a fiscal year and stage. Use `measure` and `detail` as row labels. Plot `prior_amount` and `amount` in one currency or compare individual `amount_yoy` values. Turn off grand totals. |
| National vs. Horizon Health growth | EU funding · `tblEUFunding` · `eligible = TRUE` · series DE_FK, ES_AES, AT_FWF | Group by `country` and `period`. Divide latest `amount` by the prior year's amount and subtract 1. Compare with Horizon Health growth for the same countries and year ends. |

**Mentions and award detail**

- **PubMed** (`tblPubMed`) contains one row per PMID. Filter `in_panel = TRUE`, then filter `search_ids` for a single ID such as S06. Count `pmid` by `year_ended`. [Monitor_inputs.xlsx](inputs/Monitor_inputs.xlsx) maps searches to topics and tickers. Multiple matches can belong to one paper.
- **NIH** contains one eligible parent notice per `appl_id`, dated by award notice. Filter `type = 1` and `mechanism = RP` for new research projects. To reproduce grant mentions, filter `platform_owners` or `grant_mentions` and use `fy` as columns. Count application IDs and sum `award_usd` once per ID. Amounts cover the entire award. The final fiscal year can be partial.
- **NSF** (`tblNSF`) contains one ID per award. Its obligation field is cumulative. **Contracts** (`tblContracts`) contains signed procurement actions, including negative adjustments.

## Read the European data

**EU grants.** The EU27 total includes every qualifying higher education or research organization. CORDIS records positive net allocations to each participant on the EC signature date. Health uses legal basis `HORIZON.2.1` and its subcodes. A commitment can support several years of research. Its signature date does not tell us when a lab will buy equipment.

**Institutional coverage.** The [EU27 institutions tab](inputs/Monitor_inputs.xlsx) fixes membership by CORDIS participant ID. Each recipient had positive Health commitments in both October 2022–September 2023 and October 2023–September 2024. The two EUR fields show its qualifying amounts. The 347 recipients span 25 countries. Bulgaria and Malta remain in the EU27 totals. Monthly runs read this tab even when using cached grant data. To reproduce it, run `derive_eu_cohort(readRDS("snapshot/2026-11/source_tables.rds")$europe$eu)` after sourcing `R/sources.R` and `R/europe.R`. Avoid using the selection years to assess subsequent growth.

- In **European grants**, add `eu_cohort = TRUE` to the two Horizon Health filters for individual awards. The flag identifies membership across CORDIS programmes. Leave it unfiltered for EU27 totals.
- In **EU funding**, `EU_HEALTH_347` has one row per member, including those receiving zero in both years. `measure` gives the name and `detail` gives the participant ID. The two 12-month windows end one year apart. `period` shows the latest end month, two months behind the report. A shorter Excel export preserves the full comparison.
- Both the cohort and the annual NABS07 series have `prior_amount`, `amount_yoy` and `increased`. A move from zero to positive counts as an increase. Growth rates are blank for zero or missing bases. Missing prior years stay blank. Calculate aggregate growth as the ratio of the two sums less one. Filter to one series and period first.

**Domestic coverage.** [Eurostat health R&D budgets](https://ec.europa.eu/eurostat/databrowser/view/gba_nabsfin07/default/table?lang=en) cover government allocations across recipients in each country. General university funding and other medical research can sit in separate objectives (`NABS123`, `NABS133`) with fewer reporting countries. For recorded government health R&D expenditure use `gov_10a_exp` and `detail = TE`. Its capital component is `P51G`. For more recent decisions, filter `category` to `National series` or `Institute budget` and check the [National programmes tab](inputs/Monitor_inputs.xlsx), currency and budget stage. A proposal can change before enactment.

For comparisons across countries, filter `series = gba_nabsfin07` and `detail = NABS07`. The `national_headline` flag identifies the selected series for each country, which can measure allocations, awards or expenditure. France uses its existing Eurostat health allocation here. Start a new series if you previously charted French grant starts. Joining the two measures would give a misleading growth rate.

These sources can overlap. Keep appropriations, signed grants and expenditure separate. Annual releases can lag national headlines. The workbook does not track every ministry proposal or the entire healthcare budget, which also funds care delivery, staff and reimbursement.

## Forward budgets

Open **Forward Budgets** in [Monitor_inputs.xlsx](inputs/Monitor_inputs.xlsx). The 22 controls cover 15 countries with verifiable line items and prior-year comparisons. Wider EU27 monitoring continues through the existing Eurostat, national and Horizon sources. The other 12 countries have no verified forward series in this release.

1. **Monthly runs** use `run_forward_budgets <- FALSE`. The script reads the latest successful figures through the selected month from `cache/budgets/` for each enabled source. Keep this folder between runs. With no matching local history, the workbook still has all seven sheets and omits the missing forward budget rows. The console explains how to collect them.
2. **Annual update** — set `run_forward_budgets <- TRUE` in [run_monitor.R](run_monitor.R), leave `refresh <- FALSE` and click **Source**. This works even for a saved month. After the run, set the budget switch back to `FALSE`. The first check can take several minutes, especially for the German bill (about 276 MB). The script checks official release pages and reuses annual documents at unchanged URLs.
3. In **EU funding**, filter **forward_budget = TRUE** for the annual comparisons. Check **flag** before filtering **eligible = TRUE**. If a new release cannot be verified, the reader can retain a validated edition under its actual fiscal year with a warning. An unreadable pair has blank values. Stale editions are ineligible. **budget_checked** records the extraction date. Saved issues can include documents available after month-end.

**Feed controls.** In the inputs workbook, **Enabled = No** removes a feed from the forward view. **Auto = Yes** searches for a newer edition during the annual run. To pin an edition, use **Auto = No** and update **FY**, **Source URL** and any **Second URL** together. Keep **Feed** and **Country** stable. Adding another source requires a reader in [R/europe.R](R/europe.R).

**Reading the change.** `period` is the fiscal year of `amount`. The previous year's `prior_amount` uses the benchmark in `prior_basis`. The two URL columns link to the underlying documents. Growth is blank for a zero base. Values use whole EUR, DKK, PLN or SEK. Compare like stages and scopes. Keep a ministry total separate from its research chapter, a capital line separate from its parent and a draft separate from its revision. Capital includes assets beyond lab equipment.

| Country | Lines tracked | Current / prior basis |
|---|---|---|
| Austria | Health, tertiary education and research cash budgets | Approved / prior budget. The second year of the joint budget is pinned separately. |
| Denmark | Statens Serum Institut and Independent Research Fund | Proposal / appropriation |
| Estonia | Research system and National Institute for Health Development | Proposal / budget |
| Finland | Universities, Research Council, THL and Occupational Health Institute | Proposal / original budget |
| France | Inserm, INCa, ANR and CNRS by programme and type of subsidy | PLF proposal / initial law |
| Germany | Health and research ministries, chapter 1504, four life sciences lines and six institutes' total and capital plans | Proposal / budget or plan. A separate health ministry row shows the committee revision. |
| Ireland | Gross health expenditure and capital | Budget estimate / revised estimate |
| Lithuania | Research Council, two universities and National Cancer Institute | Proposal / allocation |
| Luxembourg | National Research Fund and Luxembourg Institute of Health | Proposal / budget |
| Malta | University of Malta and its Academic Research Fund | Draft / approved estimate |
| Netherlands | Public health, science policy and university education | Proposal / proposal |
| Poland | State health and higher education and science spending | Proposal / proposal |
| Portugal | Health programme total and capital including recovery funds | Proposal / execution estimate |
| Slovenia | Health ministry, research programmes and infrastructure | Amended / rebalanced budget |
| Sweden | Forte, Research Council and research at Karolinska, Lund and Uppsala | Proposal / updated appropriation |

For example, filter `country = DE` and `period = 2027`. The ministry proposal (`FB_DE15_15`) and committee revision (`FB_DE15_15_REV`) use the same prior budget. For a closer view of lab investment, select `sector = Institute capital` and divide the sum of `amount` by the sum of `prior_amount`, then subtract one.

## Edit NIH grant mentions

Open **NIH grant mentions** in [inputs/Monitor_inputs.xlsx](inputs/Monitor_inputs.xlsx). The 74 rules search NIH titles and available abstracts independently of PubMed. The first 12 track research topics, including ctDNA, mass spectrometry, single-cell RNA sequencing and spatial proteomics. The other 62 track companies and products across sequencing, analytical instruments, diagnostics, bioprocessing and packaging.

For a **company chart**, filter `platform_owners` for a name such as Illumina. For a **topic or product chart**, filter `grant_mentions` for a label such as Mass spectrometry or NovaSeq X family. A topic alone never assigns an owner. Count each `appl_id` once per series. Grants can match multiple series, so adding them together can double-count awards. The dollar measure covers the full award and cannot identify payments to a vendor.

1. Edit an existing row or add a row below it. Choose **Yes** under **Enabled**, give it a unique **ID** and enter the **Mention** label you want to see in `grant_mentions`. Keep existing IDs stable.
2. Enter plain words or phrases in **Keywords**, separated by commas. Any one can match. The search ignores case and treats spaces and hyphens as separators. Set **Join words** to **Yes** to match both `NovaSeq X` and `NovaSeqX`.
3. For an ambiguous name, add comma-separated **Context** fragments. For example, the Revio rule requires a term such as PacBio or HiFi somewhere in the same grant. Leave this field blank to accept the keyword alone.
4. Use the same **Owner** for related products. Excel lists each owner once per grant in `platform_owners`. **Ticker** is an optional reference. For a general topic, leave both blank.

Save the inputs, close the generated workbook and source **run_monitor.R** with `refresh <- FALSE`. For a saved month, label edits and pausing a rule with **No** work offline. New matching rules or changed keywords can require a one-time NIH abstract download. The script reuses the local cache and keeps existing award amounts and dates. Grants without available abstracts use title text only and show `abstract_available = FALSE`. Refresh your Excel charts after the run.

## Classify S10 instruments

Filter **NIH** to `activity = S10`. The two editable dictionaries use only the award title. With a saved month and `refresh <- FALSE`, you can edit them and rerun offline.

- **Technology** assigns the first matching row. Put specific terms before more general ones. Unmatched titles fall under **Other instruments**.
- **Platforms** lists every vendor family matched by name or model. Use distinct terms, such as Orbitrap or FACSymphony. A title with no match stays **Unassigned**. The separate `platform_owners` field can include products mentioned elsewhere in the abstract.

Across the 38 months through November 2026, 419 of 451 S10 awards matched one of 11 technologies. Those awards account for $320.1 million of $334.2 million in funding (95.8%). Only 157 titles matched a platform family. Use the full S10 set for funding totals and the named subset for examples of vendor exposure. The subset cannot establish market share.

## How the refresh works

- [R/sources.R](R/sources.R) handles packages, dates, refreshes and US data. A new month normally reuses matching US history, refreshes at least four months and reruns the PubMed search panel. Put your contact email in `NCBI_EMAIL` in your user-level `.Renviron` for live queries. `NCBI_API_KEY` is optional. Keep the local `cache/` private.
- [R/europe.R](R/europe.R) refreshes EU and UK grants through two months before the report month. National releases follow their own calendars. For regular Swedish API use, set `SWECRIS_TOKEN`. PDF sources including most national budgets use the CRAN package `pdftools`. R tries to install the binary automatically on Windows and macOS. If needed, run `install.packages("pdftools")` in RStudio. Unavailable national feeds have blank values and a reason in `flag`. Core feed failures leave the last workbook in place.
- [R/excel.R](R/excel.R) assembles the tables, checks keys and totals, then writes Excel. The script keeps award commitments, cash outlays, budgets and spending distinct. Separate currencies and funding sources before aggregating.

[Source register](docs/sources.csv) · [Monitor inputs](inputs/Monitor_inputs.xlsx) · [Source credits](docs/DATA_CREDITS.md)
