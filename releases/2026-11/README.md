# November 2026 issue

This is the archived publishing workflow. For the current Excel-only project, see the [main README](../../README.md).

[Open the main PDF](Note/Academic_Government_Monitor_2026-11.pdf) or [download the editable PowerPoint](Note/Academic_Government_Monitor_2026-11.pptx). The slide report opens with investment takeaways, then covers US cash and grant funding, procurement, publication trends and the EU. The final two exhibits compare EU27 Health allocations with national funding.

## Slide data

- [Chart data](Note/Exhibits/Chart_series.csv) and [comparison tables](Note/Exhibits/Comparisons.csv)
- [PubMed counts, tickers and queries](Note/Exhibits/PubMed_counts.csv) and [NIH grant mentions](Note/Exhibits/NIH_grant_mentions.csv)
- [European national programs](Note/Exhibits/National_comparison.csv), [source map](Note/Exhibits/Slide_sources.csv) and [definitions](https://github.com/Seanmgard/monthly-academic-government-monitor/blob/eb35dcefb915ad1c20f9c220c8542b9a5a2a289f/docs/SLIDES.md)
- [Companion Word brief](Note/Academic_Government_Monitor_2026-11.docx) and [standalone HTML](Note/Academic_Government_Monitor_2026-11.html). Download HTML before opening it.

## Data and workflow

- [Full workbook](Monitor_Data.xlsx) covers 38 US months and 48 European grant months.
- [12-month workbook](Monitor_Data_12_months.xlsx) shortens the monthly sheets. Both copies retain the full EU funding history.
- [Workbook tables](Workbook_tables.csv) and [field types](Workbook_fields.csv) document the full export.
- [R workflow ZIP](Monitor_R_Workflow.zip) includes the same frozen records as the [source project](https://github.com/Seanmgard/monthly-academic-government-monitor/blob/eb35dcefb915ad1c20f9c220c8542b9a5a2a289f/README.md). See the [quick start](Quick_start.pdf) for setup.

## Companion brief figures

| No. | Figure | Images | Values |
|---:|---|---|---|
| 1 | NIH Cash Outlays ($B) | [PNG](Note/charts/png/01_NIH_outlays.png) · [SVG](Note/charts/svg/01_NIH_outlays.svg) | [Chart](Note/charts/data/01_NIH_outlays.csv) · [Table](Note/charts/data/01_NIH_outlays_table.csv) |
| 2 | NIH Awards ($B) | [PNG](Note/charts/png/02_NIH_awards.png) · [SVG](Note/charts/svg/02_NIH_awards.svg) | [Chart](Note/charts/data/02_NIH_awards.csv) · [Table](Note/charts/data/02_NIH_awards_table.csv) |
| 3 | Published Research Activity | [PNG](Note/charts/png/03_PubMed_activity.png) · [SVG](Note/charts/svg/03_PubMed_activity.svg) | [Chart](Note/charts/data/03_PubMed_activity.csv) · [Table](Note/charts/data/03_PubMed_activity_table.csv) |
| 4 | New NIH Research Project Grants | [PNG](Note/charts/png/04_NIH_projects.png) · [SVG](Note/charts/svg/04_NIH_projects.svg) | [Chart](Note/charts/data/04_NIH_projects.csv) · [Table](Note/charts/data/04_NIH_projects_table.csv) |
| 5 | NIH Shared Instrumentation Awards | [PNG](Note/charts/png/05_S10_instruments.png) · [SVG](Note/charts/svg/05_S10_instruments.svg) | [Chart](Note/charts/data/05_S10_instruments.csv) · [Table](Note/charts/data/05_S10_instruments_table.csv) |
| 6 | NSF Awards | [PNG](Note/charts/png/06_NSF_awards.png) · [SVG](Note/charts/svg/06_NSF_awards.svg) | [Chart](Note/charts/data/06_NSF_awards.csv) · [Table](Note/charts/data/06_NSF_awards_table.csv) |
| 7 | Federal Lab Equipment and Supplies ($M) | [PNG](Note/charts/png/07_Lab_contracts.png) · [SVG](Note/charts/svg/07_Lab_contracts.svg) | [Chart](Note/charts/data/07_Lab_contracts.csv) · [Table](Note/charts/data/07_Lab_contracts_table.csv) |
| 8 | Published Research by Theme | [PNG](Note/charts/png/08_PubMed_themes.png) · [SVG](Note/charts/svg/08_PubMed_themes.svg) | [Chart](Note/charts/data/08_PubMed_themes.csv) · [Table](Note/charts/data/08_PubMed_themes_table.csv) |
| 9 | Spatial Platforms in Published Research | [PNG](Note/charts/png/09_Spatial_platforms.png) · [SVG](Note/charts/svg/09_Spatial_platforms.svg) | [Chart](Note/charts/data/09_Spatial_platforms.csv) · [Table](Note/charts/data/09_Spatial_platforms_table.csv) |
| 10 | European Academic Funding | [PNG](Note/charts/png/10_European_funding.png) · [SVG](Note/charts/svg/10_European_funding.svg) | [Chart](Note/charts/data/10_European_funding.csv) · [Table](Note/charts/data/10_European_funding_table.csv) |

## Europe

- [EU27 research funding](Europe/EU27_Research_Funding_2026-11.pdf) and the [separate Excel workbook](Europe/EU27_Research_Funding_2026-11.xlsx)
- [European academic funding](Europe/European_Academic_Funding_2026-11.pdf)
- [Health institute funding](Europe/Health_Institute_Funding_2026-11.pdf)

## Checks

The [source register](https://github.com/Seanmgard/monthly-academic-government-monitor/blob/eb35dcefb915ad1c20f9c220c8542b9a5a2a289f/docs/sources.csv), [country definitions](https://github.com/Seanmgard/monthly-academic-government-monitor/blob/eb35dcefb915ad1c20f9c220c8542b9a5a2a289f/docs/national_dictionary.csv) and [verification notes](https://github.com/Seanmgard/monthly-academic-government-monitor/blob/eb35dcefb915ad1c20f9c220c8542b9a5a2a289f/docs/VERIFICATION.md) document the issue. To verify the files from this folder, run `sha256sum -c SHA256SUMS` or `shasum -a 256 -c SHA256SUMS`. The checksums cover the release files and the quick-start guide.
