# Monthly Academic & Government Monitor

The monitor tracks public research funding, laboratory purchases and publications across the US, UK and EU. The November 2026 edition uses US records through November, European grant activity through September and country budgets on their own reporting calendars.

### November 2026

| Open or download | Contents |
|---|---|
| [Full Excel workbook](releases/2026-11/Monitor_Data.xlsx) · [12-month version](releases/2026-11/Monitor_Data_12_months.xlsx) | Seven filterable tables. The full workbook contains 346,849 rows. |
| [Main PDF](releases/2026-11/Note/Academic_Government_Monitor_2026-11.pdf) · [Editable PowerPoint](releases/2026-11/Note/Academic_Government_Monitor_2026-11.pptx) | 12 slides with nine charts, PubMed and NIH mention tables and two European funding pages. |
| [Slide data](releases/2026-11/Note/Exhibits/) · [Slide methods](docs/SLIDES.md) | Comparison tables, chart inputs, topic queries, grant counts and full award values. |
| [Companion Word brief](releases/2026-11/Note/Academic_Government_Monitor_2026-11.docx) · [HTML](releases/2026-11/Note/Academic_Government_Monitor_2026-11.html) | The original ten-figure brief is also available. |
| [Chart library and European reports](releases/2026-11/README.md) | Figures, source values, comparison tables and the separate EU workbook. |
| [RStudio project ZIP](releases/2026-11/Monitor_R_Workflow.zip) · [Quick start](Quick_start.pdf) | The complete workflow with source definitions, controls, tests and a frozen snapshot for offline replay. |

For a large Excel file, select **Download raw file** on its GitHub page. The [source notices](docs/DATA_CREDITS.md) describe data attribution and distribution considerations.

### Monthly refresh

The main output is a 12-slide PDF and a matching editable PowerPoint. The first page summarizes the investment implications. The last two compare EU and domestic funding. See [the slide guide](docs/SLIDES.md) for definitions and editing.

**Use [refresh_month.R](refresh_month.R) each month.** The data file is always `output/Current/Monitor_Data.xlsx`. It has seven filterable Excel tables. Your pivots, formulas and charts can live in a separate workbook and stay in place when the source file changes.

[One-page quick start](Quick_start.pdf) · [Source definitions](docs/METHODS.md) · [EU countries and institutes](docs/EU27_METHODS.md) · [November source register](docs/sources.csv)

## First run

1. Unzip the entire project to a writable folder. Open `Monitor.Rproj` in RStudio. Use R 4.3 or later with Cairo PDF support. Open `install.R` and click **Source** once. It installs missing packages. The tested versions are in `tested_versions.csv`.
2. To try it offline, source `run_monitor.R`. It builds the November 2026 issue from the included records under `example/Current/`. The saved controls travel with the snapshot. Offline runs leave live output alone.
3. For live pulls, set `NCBI_EMAIL=your.name@example.com` in your user-level `.Renviron`, replacing the example address. An NCBI key is optional via `NCBI_API_KEY`. Set `SWECRIS_TOKEN` to a registered Swecris API token for regular Swedish access. Restart R after changes. Keep private credentials outside the project.

## Each month

After the US Treasury publishes the last closed month, close any open output files and source `refresh_month.R`. It collects the US, UK and EU data, reconciles the results and builds the new issue in a temporary folder. On success it moves the previous `Current` folder to `output/Archive/` and promotes the new one. A failed required check leaves the last complete workbook in place. An unavailable domestic feed gets an explicit flag and a blank value.

Open the file directly or connect your own workbook once through **Data → Get Data → From File → From Excel Workbook**. Choose `output/Current/Monitor_Data.xlsx` and select the **table names** below. Load only the ones you use. After each successful run, click **Refresh All** in your analysis workbook. Once imported, review automatic type conversions and keep identifiers as text. The generated file is replaced on refresh, so store any lasting edits elsewhere.

| Sheet | Excel table | How to use it |
|---|---|---|
| PubMed | `tblPubMed` | One PMID. Filter `in_panel` to TRUE for the note. The month is PubMed entry month. A single article may have several topics, tickers or grants. |
| NIH | `tblNIH` | One eligible parent notice per `appl_id`. Sum `award_usd` once. Filter `activity` to S10 for instruments. A core can have several notices. Use **grant_mentions** for keywords or products, **platform_owners** for product families and **abstract_available** for coverage. |
| NSF | `tblNSF` | One NSF ID by award date. Cumulative obligations include adjustments over the award’s life. |
| Contracts | `tblContracts` | One HHS or VA lab equipment action. Sum signed obligations, including negative modifications. Use `agency` to isolate NIH purchases. |
| US monthly | `tblUSMonthly` | One calendar month. NIH Treasury net outlays, gross and fiscal YTD amounts, all PubMed entries, NSF counts and contract controls. Keep totals separate from detail. |
| European grants | `tblEuropeanGrants` | One CORDIS participant allocation, UKRI lead award, German federal grant or French ANR partner share. Filter source and sector. Keep EUR and GBP separate. |
| EU funding | `tblEUFunding` | One country, source, series, native period, basis, sector and detail. Filter `national_headline` to TRUE for each country’s main series. Filter `eligible` to TRUE for usable periods. Budgets, spending, commitments, plans and cumulative balances overlap. |

The standard run includes 38 US months and 48 European grant months ending two months before the issue. EU funding follows each publisher’s own calendar. `month` is a real Excel date on the first day of the month. IDs and mixed-frequency `period` values are text. Missing amounts stay blank. Check funding basis, currency and flags before grouping. The EU-specific workbook remains separate under `Europe/`.

### Optional settings

All four settings are at the top of `refresh_month.R`. Defaults require no monthly edits.

| Change | Effect |
|---|---|
| `data_only <- TRUE` | Produce the data workbook and supporting records. Skip the note, charts and standalone EU publications. |
| `excel_months <- 12L` | Keep up to 12 months on the six monthly sheets, using each region’s cutoff. Accepts 1–48 or `NULL` for all available history. The EU funding tab, underlying evidence and note keep their entire histories. |
| `issue_month <- "2026-11"` | Choose a closed month for a live pull. A live pull can reflect revisions. The bundled offline example is the reproducible November version. |
| `full_history <- TRUE` | Recheck the full history with a fresh cache after changing definitions or investigating revisions. Normally the newest four US months are refreshed, the PubMed panel is rerun and matching historical records are reused. |

## Main PDF and PowerPoint

A standard run puts both files in `output/Current/Note/`. The seven data sheets remain separate. Charts and table values refresh automatically. Draft text is generated from the new period. Slides 8–10 cover PubMed research themes, named platforms and NIH grant mentions. Slides 11 and 12 cover EU27 Horizon Health and four domestic health programs with comparable dates.

1. To edit both slide formats, open `Note/Slide_text.csv` and change only **heading** and **text**. The first five records control the lead page. Use UTF-8 CSV.
2. Source `finish_note.R` for an offline preview. Review the analysis, tables and study links. Set `Status = Reviewed` in `Note/Front_page.md` and run the same script for an unstamped issue.
3. Pick up the files in the new Preview or Final folder. Each render preserves the original and uses the saved figures without contacting any source or changing Excel.

Nine PowerPoint charts have embedded source sheets and all 12 tables are editable. Standalone changes in PowerPoint stay in that copy. Use `Note/Exhibits/` for underlying slide values, exact PubMed searches and grant fiscal periods. `Front_page.md` and `Table_labels.csv` control the separate Word and web brief and its ten figures. A review never distributes the files.

If a data-only run needs a note later, use the snapshot path in `Support/build.txt` with `run_monitor("replay", snapshot = "snapshot/your-folder", output = "rebuild")` after sourcing `R/load.R`. The separate EU-only entry point remains `refresh_eu.R`.

## Data and checks

- `Support/Workbook_tables.csv` and `Support/Workbook_fields.csv` document row counts, fields and types. `Support/data/sources.csv` names the 45 source groups, including the fixed French research-unit roster. See [country definitions](docs/national_dictionary.csv) for the 38 national series and their endpoints.
- `Support/data/` also contains validation, revisions, national_status, eu27_updates and a checksum manifest. Larger CSVs are gzip compressed. For many-to-many links use `pubmed_hits` and `grants`. Use `nih_matches`, `nih_mention_rules` and `nih_text_coverage` for the NIH keyword and platform analysis. For individual domestic records use `national_data`. Excluded NIH rows retain their reasons in `nih_notices`. A funding observation can reappear in a national series and in grant detail.
- Leave `inputs/` alone for routine runs. The 57 searches were reconstructed from the reference conversation. **BIO, CRL, MTD, RVTY and TECH** are provisional additions to the 20 named tickers. Review these before relying on issuer exposure. When definitions change, update both Coverage and Searches in `inputs/Monitor_inputs.xlsx` and rerun the full history.
- Save snapshots for replay. Keep `cache/` private because it can hold responses and abstracts. The shipped example omits abstracts. See [source credits](docs/DATA_CREDITS.md) before redistributing data. [Verification](docs/VERIFICATION.md) gives checks and test commands.

