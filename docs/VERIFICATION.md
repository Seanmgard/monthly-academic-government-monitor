# November 2026 release checks

Data filenames refer to `output/Current/Support/data/` or the offline example in `example/Current/Support/data/`. Paths to scripts and inputs start at the project root.

**Issue through 30 November 2026.** The core US, UK and Horizon inputs were assembled on 18 December and the institute, national and expanded EU data on 19 December 2026. NIH abstract matching was added on 22 December 2026. All 185 checks in the validation table (`validation.csv`) passed.

## Source counts

| Source | Coverage checked |
|---|---|
| US Treasury | 38 monthly NIH net-outlay records |
| NIH RePORTER | 182,027 application IDs, 179,635 in scope, 451 S10 notices over the full window |
| PubMed | 61,986 topic–identifier matches including 17 books. 54,099 unique articles before screening. All 57 November query ID sets matched the XML dates. |
| NSF | 27,831 unique award IDs. The October 2025 response explicitly reported zero. |
| USAspending | 15,056 unique contract actions. Monthly counts and signed obligations reconciled to API aggregates. |
| EC CORDIS | 24,628 projects and 152,738 participants in the archive. In the 48-month window, 28,968 EU27 HES and 21,274 REC allocations passed. |
| UKRI Gateway to Research | 14,780 project records in two categories across start years 2022–2026. 4,240 MR/BB candidates, 184 distinct leads and 3,173 included starts in the 48-month history. |
| Eurostat education subset | 335 annual country values across TOTAL and GOV since 2019. 2025 was the latest complete spending year. The complete government split was 2023. |
| Germany, BMFTR | 121 institute-years across six selected institutes and five broader system lines, 2016–2026. |
| Federal Förderkatalog | 3,149 German search results, 2,979 in scope. Excluded 162 outside the window, six foreign recipients and two zero amounts. |
| French Direction du Budget | Four annexes. Ten programme and channel combinations, including zeros, reconciled to proposed credits. |
| ANR | 27,374 project rows and 85,993 partner rows in matched 2 December files. The 48-month window contains 8,700 projects and 25,990 partner records, with 6,525 eligible partner amounts. |
| RNSR | 4,760 public research units, 1,453 established biology, medicine and health units, 423 linked to Inserm. The two supervisor identifiers agreed. |
| Eurostat GBARD | 874 annual observations across the four selected objectives including total R&D. Matched annual comparison for 27 states and the EU aggregate. |
| Additional annual data | 4,690 source observations or status flags in six Eurostat files, including the broader funding input. 270 annual member-state rows for 2016–2025. |
| DG REGIO | 3,551 source lines, eight full cycles, 504 cycle, country and field checks against the grouped endpoint. 155 distinct programmes in October. |
| Domestic programme collection | 38 series covering 27 member states. 1,134 download entries for the 25 additional states. 46,658 domestic observations in the corresponding evidence file. |
| Institution comparisons | 3,439 EU education and research participants across all fields during the window. 4,872 qualifying Horizon Health participant allocations. 27 fixed examples with 13 matched domestic series. |

## Selected calculations

Three months cover September through November, except where stated. Calculation inputs are retained at full precision.

| Measure | Prior year | Current | Change |
|---|---:|---:|---:|
| NIH cash outlays | $11.507B | $11.514B | +0.1% |
| NIH grant awards | $5.052B | $5.223B | +3.4% |
| New RP awards | 1,239 | 2,077 | +67.6% |
| Mean new RP award excluding multiyear funding | $682,026 | $665,867 | −2.4% |
| S10 awards, 12 months | 128 | 168 | +31.3% |
| S10 dollars, 12 months | $108.0M | $112.9M | +4.5% |
| NSF awards | 510 | 236 | −53.7% |
| HHS and VA net contract obligations | $148.3M | $199.3M | +34.4% |
| Screened PubMed articles | 3,717 | 5,192 | +39.7% |
| All PubMed entries | 430,605 | 434,285 | +0.9% |

- The unrounded NIH cash difference is $6,948,120.11, or 0.0604%. September represented 1,897 of the 2,077 new projects.
- The January–November comparison is +7.0% for grant dollars and −1.6% for agency cash. Thirty of 50 academic recipients had higher three-month funding.
- The 12-month S10 count increased by 31.25%. The publication uses conventional half-up display rounding.
- HHS accounted for $33.1M of the $51.0M increase in combined obligations. November alone was $6.8M versus $9.3M. The cumulative figures can be affected by posting lags.
- The public article records underlying all three November summaries were checked against the study abstracts. The monitor does not independently validate those study results.

## European cross-checks

For the 12 months to September, comparisons use October 2024–September 2025 and October 2025–September 2026.

| Measure | Prior | Current | Change |
|---|---:|---:|---:|
| EU27 Horizon educational institutions | €3.768B | €3.724B | −1.2% |
| HES projects | 2,992 | 3,095 | +3.4% |
| Health allocations to HES | €334.6M | €276.5M | −17.4% |
| Health allocations to REC | €306.9M | €294.6M | −4.0% |
| Health, HES plus REC | €641.5M | €571.0M | −11.0% |
| Distinct funded Health participants | 557 | 511 | −8.3% |
| Distinct Health projects | 163 | 168 | +3.1% |
| Separate REC allocation series | €3.312B | €2.709B | −18.2% |
| UK academic-led MR/BB starts by value | £654.1M | £729.7M | +11.6% |
| UK grant starts | 660 | 637 | −3.5% |
| Mean UK grant | £991K | £1,145K | +15.6% |
| Median UK grant | £705K | £730K | +3.6% |

- Independently rebuilt all 2,592 month × country × recipient-sector cells from the Commission's [Excel release](https://cordis.europa.eu/data/cordis-HORIZONprojects-xlsx.zip). Net allocations, Health amounts, project counts and institution counts matched the CSV implementation. No eligibility decision depended on subject tags.
- Checked 2,299 UK MR/BB candidates with 2024–2026 start dates against the separate CSV response. Project IDs, lead IDs, categories, start dates and every available grant value matched. One /2 record had no value in either format. The screen already excluded it. The CSV does not contain finance IDs, so code selection relies on the JSON response.
- In the current comparison year, 182 UK grants worth £140.4M lacked a named funder. The codes allow them to stay in the sample without assigning them to a specific council. On the EU side, 11 of 27 member states gained HES funding.
- A separate JSON-stat reader reproduced all 335 Eurostat values and status flags. All 27 country spending records for 2025 were provisional, two also estimated. Germany and France represented 42.3% of EU27 higher education spending and 23.4% of the latest Horizon education allocations. These observations have different measurement periods and coverage.

## Health institute and national funding checks

Comparisons on grant starts and EC signatures use the two 12-month periods ending September 2025 and September 2026. Annual budgets have their own year and status.

| Measure | Prior | Latest | Change |
|---|---:|---:|---:|
| German federal AA funding, all domestic recipients | €498.9M | €700.9M | +40.5% |
| Excluding the largest reference in each period | €415.2M | €506.9M | +22.1% |
| Five matched German centres | €11.3M | €16.7M | +48.6% |
| French ANR partner amounts at 1,453 fixed units | €352.4M | €378.7M | +7.5% |
| Of which at 423 Inserm-linked units | €196.0M | €207.7M | +6.0% |
| Direct Horizon Europe allocations to Inserm | €63.74M | €28.91M | −54.6% |
| German institutional plans, 2025 to 2026 | €1,070.9M | €1,133.0M | +5.8% |
| Inserm subsidy, 2026 initial law to original 2027 bill | €738.8M | €749.2M | +1.4% |
| INCa selected credits, same law and bill | €109.8M | €112.4M | +2.4% |
| EU27 health objective, 2024 to 2025, estimated | €8,709.8M | €8,677.7M | −0.4% |

- BMFTR reported higher planned funding at all six institutions. HZI and DKFZ accounted for €37.8M of the €62.1M increase. At HZI the state component rose €25.3M and the federal part fell €4.3M. German institutional funding therefore includes a material state contribution.
- The German catalogue shows 846 commitments versus 656. [Charité reference 01KX2626](https://foerderportal.bund.de/foekat/jsp/SucheAction.do?actionMode=searchlist&suche.detailSuche=false&suche.schnellSuche=01KX2626) is a €194.1M infrastructure project beginning July 2026, or 27.7% of the current total. The prior maximum was €83.7M. The five direct recipients had 25 starts versus 31. BIH has a distinct budget line, with no standalone catalogue match.
- At the Inserm-linked labs the median partner amount rose from €231,406 to €244,200. There were 850 partner awards on 583 projects across 176 funded labs, versus 843 awards on 567 projects at 182 labs. All 176 latest funded units had more than one supervising SIREN. The direct CORDIS series tracks Inserm’s own organisation ID. Its project count fell from 59 to 35. The two populations differ.
- Out of 8,700 in-window ANR projects, 8,690 reconcile, five have different reported project and partner totals and five lack a project amount. Four panel awards totalling €408,760 across two projects are flagged for differences. The Inserm-linked subset includes one such row worth €54,253. The model uses reported partner values throughout. The source-wide audit also found 32 partner-only project keys carrying no positive amounts, one nonfunded key mismatch and two undated historical project records. No amounts from these unmatched or undated records enter the chart.
- A separate reader matched the SHA-256 values of all ten national source files or exports, reconstructed the German institutional rows, checked all 3,149 German references and all 25,990 French partner records against the original downloads and regenerated the selected French subsidy lines and all 874 Eurostat health records and flags. The French operator payment plan totals €1,398,823,262. Keep the separate €42M asset-plan investment figure out of that sum.
- Tested changes to monthly amounts and to a budget status label alone. Both appear in Revisions. The budget year selection moves back as a unit if any member state is missing, and the German comparison never mixes actual and planned lines.


- Independently reproduced the 768 monthly participant amounts in the institute panel from the Commission’s alternative XLSX release.

## EU27 results and coverage

| Measure | Period | Coverage | Amount |
|---|---|---|---:|
| Domestic government funding to higher education and government performers | 2023 | 27 states | €97.229B of €124.39B, 78.2% |
| All-source R&D at these performers | 2024 | 27 states | €132.424B |
| Health objective in national budgets, sum of states | 2025 | 27 states | €8.678B |
| Government health R&D expenditure, COFOG | 2024 | 26 states | €29.454B |
| Medical and health sciences, both sectors | 2023 | 25 states | €24.696B |
| Instruments and equipment, both sectors and all disciplines | 2023 | 17 states | €2.885B |
| Cohesion policy eligible costs selected | June to October 2026 | 27 states | €12.053B to €13.341B |
| Declared eligible expenditure | June to October 2026 | 27 states | €2.658B to €3.265B |

- Thirteen countries recorded an increase in Horizon Health funding across the two sectors. The comparison involves all eligible participants, independent of the 27 examples.
- Every national headline has a figure in the supplied release. Twenty-six come from domestic publishers or official data services and Cyprus uses the partial RIF index in OpenAIRE. Six examples have direct domestic budget or recipient measures, seven have links to a project and 14 lack a fixed domestic match.
- The Polish population check reconciled 49,168 distinct project identifiers. The Netherlands disclosed 2,520 of 2,578 amounts for its latest reporting year. The 2026 Spanish call has no decisions in this release. The Austrian and Spanish headline rows use event dates. Cyprus has only 14 indexed starts in 2025 and the quarterly coverage screen retains 2024.
- Domestic series retain their published currencies and accounting bases. The country releases can be older than the issue. The coverage register (`national_countries.csv`) includes the period, prior period, disclosure counts, checks, links and limitations.

## Reproducibility and file tests

The data workbook was rebuilt from the November 2026 snapshot. The underlying data and all 10 PNG and SVG chart sets matched the prior release. Updating instructions in the input workbook left its search, tagging and display definitions unchanged. The frozen snapshot retains the original input file fingerprint.

| Data sheet | Rows | Columns |
|---|---:|---:|
| PubMed | 54,099 | 30 |
| NIH | 179,635 | 36 |
| NSF | 27,831 | 11 |
| Contracts | 15,056 | 15 |
| US monthly | 38 | 11 |
| European grants | 62,919 | 20 |
| EU funding | 7,271 | 19 |
| **All seven** | **346,849** | |

- All 185 source checks passed. A second implementation verified checksums and counts for 124 data exports and recomputed chart inputs from the evidence.
- The workbook has seven visible sheets, one table per sheet, filters and frozen headers. It contains no worksheets for analysis, embedded charts, formulas, external workbook links or macros. IDs are text and monetary amounts are numeric.
- Every value in the workbook was checked against its R export, including 8,520,098 populated data cells. The 12-month workbook separately passed the seven-sheet and source-total checks with 2,800,454 populated data cells.
- Eligible NIH notices reconcile to monthly dollars, S10 and counts. Distinct eligible PubMed articles, NSF awards, contract transactions, signed obligations and Treasury outlays reconcile across the 38 US months. All four grant sources reconcile across the 48 European months. Each of the 27 EU members has a designated national series.
- Tests exercised an empty table, leading zeros, special characters, formula-like text, shortened date windows, a missing national feed, a changed input definition, stale copy, a failed folder promotion and a repeated run that preserved user files in the archive.
- The main PDF and PowerPoint each have 12 slides. The presentation contains nine editable charts with embedded data and 12 native tables. The PDF has 12 bookmarks and three live study links in addition to its source links. The Word and web briefs retain their own 10-figure sequence.
- Distinct PubMed IDs were independently counted for both 12-month periods and both three-month periods across the 56 topic and platform screens. The 57th search is an institution screen.
- Of 179,635 eligible NIH parent notices, 179,566 had a usable abstract and 69 relied on the project title. Rechecking 4,532 grant and term pairs verified application-level counts and dollars including within-company deduplication. Five FY26 grants named both Visium and Xenium, so 35 and 33 individual product records produced 63 distinct grants worth $35,646,965.
- A live test against NIH RePORTER returned the requested abstract data for a page of 500 applications. The saved US, UK, European and PubMed source figures retain their original release dates. This issue uses the frozen observations for the report and does not replace them with a new live vintage.
- The separate EU run passed 114 checks. The EU workbook kept its 26 sheets and two charts. Its Office files match the existing release apart from the creation metadata.

## Repeat the checks

Open Monitor.Rproj, source install.R and run_monitor.R, then source tests/test_offline.R and tests/test_slides.R. Three optional independent checks use Python 3.9 or newer with the standard library.

    python tests/check_workbook.py
    python tests/check_exports.py
    python tests/check_slides.py

The first checks the seven Excel tables against their source controls. It can also take output/Current as its argument for a live or data-only build. The second checks the full saved issue, including the publication files. The third repeats the slide-level PMID and NIH checks and compares each chart with the data in its embedded workbook. The bundled snapshot tests do not contact live services. A live run can include later revisions.

