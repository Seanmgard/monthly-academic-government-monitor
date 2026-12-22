# Monthly monitor slides

The main PDF and editable PowerPoint share a 12-page layout. Each exhibit has an investment takeaway, evidence on the left and commentary on the right. The full data workbook has seven tabs. Slide calculations stay outside Excel.

## Run and edit

1. Source **refresh_month.R** in RStudio after the monthly Treasury release. To replay the included November 2026 issue offline, source **run_monitor.R** instead. All processing uses the R packages in **install.R**.
2. Open the PDF in **output/Current/Note/**. The offline equivalent is **example/Current/Note/**. Each refresh drafts new commentary and recomputes the data. The saved November analysis loads only when the matching dates, presentation data and issue identifier agree.
3. For consistent PDF and PowerPoint edits, change **heading** and **text** in **Note/Slide_text.csv**. The first five lines of data control the opening slide. Each slide uses one headline and four points. Keep the slide, field and issue columns intact. Save as UTF-8 CSV. The renderer will flag copy that is too long.
4. Review the commentary, signs, paper links and data windows. Set the status in **Note/Front_page.md** to **Reviewed** and source **finish_note.R**. If the status remains Draft, this produces a preview. The finish step works from the saved issue, preserves the data workbook and writes a new folder. To finish the offline example, set run_folder to "example/Current" in **finish_note.R**.
5. For a one-off presentation edit, use PowerPoint's **Edit Data** for a chart. The chart datasets are embedded. PowerPoint edits are local to that copy and do not update the R-generated PDF. The Word and HTML briefs retain the ten-figure format. Their narrative and figure labels live in **Front_page.md** and **Table_labels.csv**.

## Fixed monthly exhibits

| Page | Measure and reporting period | Evidence in Support/data |
|---:|---|---|
| 1 | Year-over-year growth in rolling 12-month NIH outlays and grant awards. The European comparison ends two months earlier. | monthly, health_allocation |
| 2 | Monthly NIH net outlays. Year-to-date starts in January. | treasury, monthly |
| 3 | Monthly new NIH research project grants, type 1 and RP. The three-month funding rows cover all eligible parent grants. | nih_notices, nih_monthly, top50_breadth |
| 4 | S10 funding by technology over two adjacent years. The table covers all S10 grants, including categories omitted from the chart. | s10_grants, technology_terms |
| 5 | Distinct NSF award IDs and the Major Research Instrumentation subset. Excludes magnetic resonance false matches. | nsf_awards, nsf_monthly |
| 6 | HHS and VA net contract obligations, PSC 6640. Include negative actions and modifications. | contracts, supplier_obligations, supplier_aliases |
| 7 | Distinct screened PubMed papers, with review and named-platform subsets. Each underlined study heading links to its PubMed record. | papers, pubmed_monthly, featured |
| 8 | Top 13 themes by current 12-month volume. Related companies reflect exposure to research topics. | query_definitions, topic_monthly, pubmed_hits |
| 9 | Fixed list of 14 company and platform searches ranked by the latest 12-month count. | query_definitions, topic_monthly, pubmed_hits |
| 10 | NIH grant title and abstract mentions by fiscal year. Distinct awards and full grant values. | nih_mention_rules, nih_matches, nih_text_coverage, nih_notices |
| 11 | Horizon Europe Health, EU27 higher education and research organisations, positive net contributions by signature date. Largest six countries by latest amount appear above the EU27 totals. | health_participants, health_allocation, health_country_totals |
| 12 | Matched 12-month comparisons of four domestic programs and Horizon Health in the same countries. No combined total. | national_countries, health_grants, health_countries, health_country_totals |

The **Note/Exhibits** folder supplies chart series, comparison tables, all screened PubMed topics, the grant mention matrix, domestic program growth and source links. Chart percentages use 100 for 100%. Other CSV growth fields use 1 for 100%. Signed amounts and unrounded observations drive the calculations.

## PubMed and company exposure

Use the entry date in PubMed. Count one matching PMID once within each search and once across the overall panel. Exclude preprints, flagged notices, books and affiliation-only matches. A paper can match several searches. The table's last two columns compare the last 12 months and last three months with their respective year-earlier windows. For November 2026, those are December 2025 through November 2026 and September through November 2026. The earlier periods are December 2024 through November 2025 and September through November 2025.

Review counts include the records flagged as reviews or meta-analyses by PubMed publication type. Removing that flag leaves a broader set than original primary studies. To assess penetration, check whether studies generated fresh data or reused public datasets. Ticker mappings are research exposures. They do not establish product purchases or market share. The saved search rules, reconstructed from the reference conversation, govern the numbers. The reference photos supply layout examples.

## NIH grants

The saved example starts from the original 38-month notice file, assembled on 18 December 2026. On 22 December the title screen was supplemented with NIH RePORTER abstracts retrieved by application ID. Of 179,635 positive in-scope parent notices, 179,566 had usable abstracts. The other 69 used titles alone. Live refreshes request AbstractText with ProjectTitle in the same RePORTER call. New data snapshots retain flags and the rulebook. Raw abstracts stay out of both the saved replay and Excel.

- Filter the NIH tab by **grant_mentions** for products or keywords, **platform_owners** for the union of tracked products under a company and **abstract_available** for coverage. Sum **award_usd** once per **appl_id**. The table keeps grants without matches.
- The screen normalizes case, line breaks and hyphens, and matches whole tokens. Mass spectrometry and ctDNA are literal keyword screens. The wider PubMed liquid biopsy definition is different. Generic product names require the context shown in **nih_mention_rules.csv**. A company roll-up counts distinct application IDs across its tracked products. It excludes references to the manufacturer alone.
- Sequel II is assigned to PacBio. The saved issue has no qualifying Vega or Atera mentions. They remain in the dictionary and appear if matches occur. One grant can name multiple platforms and more than one issuer, so adding product or company rows double counts.
- An award value is the entire grant associated with a mention. A mention may refer to a planned analysis, a prior study or an instrument already in the lab. For equipment funding use the S10 exhibit. For direct federal contracts use the signed obligations exhibit.
- The federal fiscal year runs from October through September. A star marks a partial year. FY27 in this issue covers October and November 2026 only. The 38-month history permits two or three complete fiscal years. When only two fit, the spare column shows a matched prior FY-to-date comparison. The source CSV gives exact start and end months.

## European coverage

The two-page summary uses the year through September 2026 for both grant systems. The full European supplement and workbook cover all 27 member states. Germany tracks direct federal health research projects by start date. France tracks positive ANR partner shares for health and biology labs by project start. Spain uses ISCIII Strategic Action in Health decisions. Austria uses FWF approvals tagged for medicine or health. These four programs were selected because they support a repeatable comparison period in euros. Each country’s rate compares its own series with the same series one year earlier. The instruments differ in sector coverage, timing and award rules. Unavailable or unmatched domestic series appear as missing and drop out of the chart. Eurostat’s 2025 government health R&D budget is separate annual context.

Read [the EU27 methods](EU27_METHODS.md) and [the full source register](sources.csv) for the remaining national sources, flags and data definitions.
