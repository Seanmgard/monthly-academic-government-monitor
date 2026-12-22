# Source register and calculation rules

Data filenames refer to `output/Current/Support/data/` or the offline example in `example/Current/Support/data/`. Paths to scripts and inputs start at the project root.

The monitor has 45 source groups. The refresh checks 44 and uses one frozen French research-unit roster. Seven of the groups are separate Eurostat datasets. The [EU27 methods](EU27_METHODS.md) list the national screens, fixed examples and reporting rules. Each source is counted once even when it needs multiple files or API calls. The input workbook sets the searches and the fixed US cohort sets the breadth comparison. The downloadable [source register](sources.csv) contains endpoint addresses, date fields, filters, row counts and chart references.

## How to read the outputs

[The main slide guide](SLIDES.md) maps the 12 PDF and PowerPoint pages to their data sources. Figure numbers in this document and in the source register refer to the companion Word and web brief. In addition to the original grant fields, RePORTER now supplies grant abstracts for the keyword and platform comparison. The snapshot stores application-level flags and discards the abstract text.

## Observation policy

- Run once the Monthly Treasury Statement is available for the last completed calendar month. The target month is explicit. Requesting an unavailable month stops the build.
- Pull 38 months through the issue month for US government and PubMed measures. Pull 48 months through the separate European grant cutoff. This supports 36 complete rolling three-month observations. Use calendar months for the grant and article series. Retain each annual budget’s source year and reporting status.
- The main slide compares matching trailing years. The companion brief normally compares the last three months with the same three months a year earlier. “12 months” covers the year ending in the issue month for US instruments and two calendar months earlier for European grants. “Cal. YTD” runs from January of each comparison year through its corresponding month. The two windows always have the same length.
- Monthly values count the dated event. Sum monthly flows over three or twelve months before computing growth. Y/Y equals the current value divided by the prior value minus one. Share changes use percentage points. A missing or nonpositive base displays as “n.m.” or a blank. Compute changes before rounding. US amounts are nominal dollars. Horizon and Eurostat figures are in nominal euros. National programmes use their reported currencies. The UK sample uses pounds. B, M and K denote billions, millions and thousands.
- An award notice, a cash payment, an obligation and a publication describe different events. Their amounts or counts cannot be added to estimate demand. No outside sales series enters the note.

## Sources 1–14

### 1. Treasury cash outlays

[Monthly Treasury Statement, Table 5](https://fiscaldata.treasury.gov/datasets/monthly-treasury-statement/) · Figure 1 · R/nih.R

Use GET on `https://api.fiscaldata.treasury.gov/services/api/fiscal_service/v1/accounting/mts/mts_table_5`. Select the entire range of record_date and classification_desc equal to **National Institutes of Health**. Require exactly one row per month. Read current_month_net_outly_amt. Retain gross, agency line number and fiscal YTD fields for audit. Display a pair for each of the last 12 months and its counterpart one year earlier.

The NIH line covers agency-wide net spending, including activities outside the RePORTER grant panel. Timing, coverage and multiyear funding can all produce differences between the two measures.

### 2. NIH grant awards and instruments

[RePORTER Projects API v2](https://api.reporter.nih.gov/) · Figures 2, 4 and 5 · R/nih.R and R/analysis.R

POST to `https://api.reporter.nih.gov/v2/projects/search` using NIH, exclude_subprojects and award_notice_date from month start to month end. Sort by application ID. Request 500 records per page. Split large date ranges below the API ceiling and reconcile page totals and unique appl_id values.

- **Eligibility.** Keep NIH, no subproject, positive award_amount and the fiscal year corresponding to the notice date. The federal fiscal year begins in October. Include mechanism_code_dc in CO, OR, OT, RC, RP, SB, TI and TR. Exclude activities OT2 and OT3. Each included application is one notice. This defined panel can differ from a broader official NIH total. The reference extract contains 182,027 applications, 179,635 in scope.
- **Grant dollars.** Figure 2 shows 24 monthly sums, split on multiyear_award_flag Y or N. The table’s MYF share uses dollars over the last three months. Funding for several years can be recognized upfront. The series keeps the original notice date without allocating dollars to future years. See the [NIH explanation of the multiyear flag](https://grants.nih.gov/news-events/nih-extramural-nexus-news/2026/12/recent-nih-multi-year-funding-trends-and-a-new-reporter-feature-to-enhance-transparency).
- **Research projects.** Restrict to mechanism RP for Figure 4. Type 1 identifies new awards, 2 identifies competing renewals and 5 identifies noncompeting continuations. This excludes SBIR/STTR from the new-project count. Each bar covers three months. The table’s MYF percentage uses the **number** of new awards. Divide total new RP dollars by the corresponding count. The ex-MYF calculation removes flagged dollars and flagged applications together. Distinct contact and all-PI profile counts are monthly. Do not sum them across months.
- **Academic breadth.** Rank US organization type 10 recipients by eligible FY2024 grant dollars, using organization.org_ipf_code. Store the first 50 IDs in inputs/Academic_cohort.csv. Every institution remains in the denominator, including zero-award months. A strict increase in three-month dollars counts as up. The ranking does not roll with the issue date. Different organization IDs can represent parts of one university system.
- **Instrumentation.** Activity S10 is a subset of grants. Figure 5 compares the latest 12 months with the preceding 12. The Technology sheet assigns the first matching title category. Display microscopy, mass spectrometry, magnetic resonance, cytometry, genomics and spatial, and the remainder. Short alphabetic codes need letter boundaries. Platforms preserves every manufacturer match. Replacement and upgrade wording is a title screen. An award does not prove an order, delivery, placement or market share.
- **Other exports.** Direct and indirect costs can fail to sum to the award amount. The difference remains unallocated. upcoming_project_ends lists the latest visible Type 1, 2 or 5 RP notice per core ending in the next six months. Extensions and later renewals are possible. Treat this as a follow-up list only.

There were no eligible new RP notices in October or November 2025 in the supplied release. NIH describes the funding lapse in its [awards by month overview](https://grants.nih.gov/news-events/nih-extramural-nexus-news/2026/04/nih-awards-by-month). The note calculates the base effect directly from the panel.

### 3. PubMed research activity and papers

[NCBI E-utilities](https://www.ncbi.nlm.nih.gov/books/NBK25497/) · Figures 3, 8 and 9 and three paper links · R/pubmed.R and R/selection.R

Use ESearch and EFetch at `https://eutils.ncbi.nlm.nih.gov/entrez/eutils/`, database pubmed. Use EDAT for selection and the XML PubMed history date for the monthly bucket. Preserve electronic and journal issue dates separately. An article can enter PubMed after journal publication. An optional API key raises the request rate. The scripts throttle both modes.

1. The Searches tab has 39 named screens, 17 themes and one Broad Institute affiliation screen. R joins comma-separated alternatives with OR, adds each populated Also include group with AND and applies Exclude as NOT. Each field is quoted and tagged. Exact queries and ticker mappings appear in Searches and query_definitions.csv.
2. Split requests exceeding 9,999 PMIDs, batch article XML in groups of 200 and compare complete ID sets. Save translations, counts, warning strings and response hashes. Recheck every enabled search separately for the issue month. A known zero-hit message is allowed. Unexpected search warnings stop the build.
3. Exclude books, flagged preprints, notices and linked correction or retraction flags, and entries matching only the institution search. Reviews stay in the total. Figure 3 counts a PMID once across all eligible searches. All-PubMed intake is an unfiltered EDAT count. It provides a scale comparison for changes in overall indexing.
4. Figure 8 shows six fixed themes, in order S06 spatial RNA, G09 long reads, D08 liquid biopsy MRD, A05 data-independent acquisition proteomics, B10 cell therapy manufacturing and D09 multi-cancer screening. Figure 9 uses S02 Visium, S03 Xenium and S04 CosMx or GeoMx. A study can count in several series. Do not add topic totals. The coverage.csv file separately counts unique named and theme matches.
5. GrantList records match a RePORTER core only when a cited agency indicates NIH and the grant ID contains an activity, institute and six-digit serial. A match does not identify which fiscal year paid for a paper. An absent link can reflect incomplete citation metadata or grants outside the 38 months.

**Fixed paper rules.** Require a screened article entered this month. Exclude flagged notices, preprints, reviews, meta-analyses, editorials, comments, letters, news, missing titles and older deposits. The latter flag compares an available publication month with the month containing the first day of the entry month minus 92 days. Preserve the underlying dates so an analyst can distinguish indexing and publication.

| Slot | Eligible records | First priority |
|---|---|---|
| Diagnostics | D08 or D09 plus clinical-evidence language | Also matches at least one of D01 through D05 |
| Long reads | G03, G04, G05 or G09 plus comparison language | Both a PacBio screen and G05 Oxford Nanopore |
| Proteomics | A01, A05 or A07 plus comparison language and proteomics, plasma-protein or Olink terminology | Both A01 mass spectrometry and A07 Olink |

Within a tier, sort by score descending, entry date descending and PMID ascending. The score assigns 4 points for relevant study-title language, 2 for selected priority topics, 5 for a comparison with multiple named owner tags, 3 for clinical-evidence terms, 2 for comparison language, 2 for quantitative language and 1 for a named match. R/pubmed.R contains every expression and exclusion penalty. These flags prioritize reading. They cannot validate design or clinical benefit. Keep the five highest candidates in each slot and feature position one. Do not repeat a selected PMID. An empty slot stays empty. Fresh drafts quote a shortened title and link to PubMed.

The November issue uses abstract-reviewed summaries for [43014086](https://pubmed.ncbi.nlm.nih.gov/43014086/), [43046934](https://pubmed.ncbi.nlm.nih.gov/43046934/) and [43040434](https://pubmed.ncbi.nlm.nih.gov/43040434/). The proteomics study appeared online in August and entered PubMed in November. A named mention can reflect a comparison or reuse of an existing dataset. A platform disclosed only in full-text Methods can be missed.

### 4. National Science Foundation awards

[NSF Award Search](https://www.nsf.gov/awardsearch/) · Figure 6 · R/government.R

GET `https://www.research.gov/awardapi-service/v1/awards.json` with inclusive dateStart and dateEnd. Partition above 1,000 records and reconcile each group to the API count. Retain agency NSF and count unique IDs by award date across all disciplines. A month with an explicit API zero is retained. Flag Major Research Instrumentation by title or program. A magnetic-resonance exclusion narrows the MRI acronym match. Program identification takes precedence.

Cumulative obligations and estimated totals remain in the detailed file. They are unsuitable for measuring monthly flows. This broader funding indicator also includes non-life-science disciplines.

### 5. Federal laboratory procurement

[USAspending API](https://api.usaspending.gov/docs/endpoints) · Figure 7 · R/government.R and R/suppliers.R

POST to spending_by_transaction, spending_by_transaction_count and spending_over_time under `https://api.usaspending.gov/api/v2/search/`. Use prime contract types A, B, C and D. Restrict the top-tier awarding department to HHS or Veterans Affairs and the product or service code to **6640, Laboratory Equipment and Supplies**. Group by Action Date and sum signed Transaction Amount, including reductions. Never sum lifetime ceilings.

Reconcile each month to API counts and net totals within 1.5 cents. Check the generated award key, action date and modification together. Re-sort on a second page grid if tied amounts duplicate an action at a page boundary. Unresolved discrepancies stop the build.

The chart includes every in-scope recipient. The table holds six groups fixed in order, Abbott, Siemens Healthineers, Danaher, Roche, Thermo Fisher and bioMérieux. Supplier rules normalize punctuation and apply exact names or anchored prefixes on word boundaries. Ambiguity stops the run. Legal recipients, distributor activity, classification choices and later modifications can all affect attribution. Obligations can precede delivery or payment.

### 6. European Commission, CORDIS Horizon Europe

[Horizon Europe CSV ZIP](https://cordis.europa.eu/data/cordis-HORIZONprojects-csv.zip) · Figure 10, country page and Excel · R/europe.R

Download the full archive once per retrieval date. The official field descriptions are in its nested documentation ZIP. Read project.csv, organization.csv and legalBasis.csv with the exporter's quoted semicolon field boundaries. Reject schema changes, unknown joins and nonnumeric contributions. Track archive date, digest, row counts and the latest signature date in cordis_archive.csv. Free text can contain embedded quotes and line breaks. Preserve the organization order field to distinguish several valid allocations to one institution on the same project.

- Join organization.projectID to project.id on Horizon Europe. Group by the calendar month of **ecSignatureDate**, when the Commission signs the grant agreement. The extract contains current terms and statuses. A new release can restate earlier signatures. Include historical records even if a project later closed or terminated. Exclude missing signature dates from the dated series and disclose them in cordis_scope.csv.
- Require positive **netEcContribution**, in nominal euros, at the participant level. It accounts for linked third-party transfers. Include all funded roles and distinguish them by project, organisation ID and order. This avoids assigning the whole consortium grant to every partner. Aggregated project-level maximums provide a rough check only. The participant file can differ after revisions.
- Country is the participant's registered country. Use the same 27 codes throughout, AT BE BG HR CY CZ DK EE FI FR DE EL HU IE IT LV LT LU MT NL PL PT RO SK SI ES SE. EL is Greece. Exclude nonmembers, including the UK, Norway and Switzerland. Retain the EU country allocation on a project with non-EU partners.
- The main **HES** series is the EC category Higher or Secondary Education Establishments, across disciplines. It extends beyond universities. Count distinct projects with at least one qualifying allocation. Count a multinational project once at EU level and once in each country involved. Its country counts cannot be added to obtain the EU total.
- For **Health**, identify project IDs with legalBasis HORIZON.2.1 or a code starting with `HORIZON.2.1.` followed by a subcode. Use membership once per project, regardless of the number of codes. The HES line in Figure 10 sums education allocations only. Its table and the EU27 supplement also show the REC component and the combined HES plus REC result. Count projects and recipient IDs distinctly across both sectors. Keep the narrower HES line in the European country comparison. This captures the Horizon Health cluster, which is narrower than all life-science research. A broader subject-tag screen would be vulnerable to reporting delays.
- Retain **REC**, the separate Research Organisations category, for the country and workbook comparisons. It covers institutions such as CNRS and Max Planck. The main HES total excludes them. The measure omits national funding programmes, block grants and other non-Horizon awards.

The source files contained seven projects lacking signature dates. Ten undated HES rows worth €10.48M were excluded from dated totals in the reference release. The analyst files preserve out-of-window and undated allocations with their reason. Never publish recipient-level net allocations as project costs, monthly payments, orders or supplier sales.

### 7. UK Research and Innovation, Gateway to Research

[API v3 specification](https://gtr.ukri.org/openapi.yaml) · [Update calendar](https://gtr.ukri.org/find-research-and-innovation/data-updates) · [Data definitions](https://gtr.ukri.org/find-research-and-innovation/understanding-the-data-on-gtr) · Figure 10 and UK starts · R/europe.R

Use GET on [awards](https://gtr.ukri.org/api/v3/awards) with each relevant project start year, two repeated category parameters, size 100 and all pages. Retain **Research Grant** and **Research and Innovation**. The combination limits distortions from changes in category usage. Query all funder names because recent records can carry the literal label “UKRI Funder Unavailable”. Require complete pagination, distinct award IDs and a single lastDataRefreshDate across award and organization responses. Use the new keyless JSON endpoint. The CSV export lacks the finance ID.

1. Read financeAwardId. Strip one optional leading UKRI/ for prefix matching. Keep **MR/** and **BB/** finance references as fixed medical and bioscience indicators. These are code families across funders. The screen cannot be described as total MRC or BBSRC spending. Grant records outside those codes, fellowships, training awards, charities and other systems are outside scope.
2. Request the official organisation record from `/api/v3/organisations/{leadOrgId}`. Match the lead ID, country United Kingdom and type Academic. This is the agency's classification and can include research institutes. Omit unknown types. Keep an exclusion count and the original label. No manual organization crosswalk is needed.
3. Keep the original-reference suffix **/1** only. This limits double counting of transferred or reissued project records. A later suffix alone does not prove a transfer. Some legitimate later references will be excluded. Screen for positive totalGrantValue and unique finance IDs. Use the date portion of startDate as provided, across current and closed projects. Exclude future and out-of-window starts.
4. Sum whole committed award values in nominal pounds by start month. Only the lead organization is used for geography. A consortium may share the money. This is a project-start indicator. It cannot establish the signing month, the amount paid to one institution or grant cash outflows.
5. Disclose the share of value without a named funder, and keep it in the code-based screen. In this issue that was 182 of 637 starts and £140.4M of £729.7M. The prior comparison had one such start worth £0.7M. The uk_grant_summary file splits the two code families and shows mean and median grant size. Filter European grants to UKRI to locate the included starts. The CSV package also retains excluded candidates and category counts.

### 8. Eurostat, annual higher education R&D

[Data browser](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdfund/default/table?lang=en) · [JSON-stat feed](https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/rd_e_gerdfund?unit=MIO_EUR&sinceTimePeriod=2016&lang=en) · Country detail, HTML and EU baseline · R/europe.R

Use rd_e_gerdfund, R&D expenditure by sector of performance and source of funds. Pull annual observations in **MIO_EUR** from 2016, retaining HES and GOV performer sectors. Use the HES subset from 2019 for the education comparison in R/europe.R. Retain TOTAL and GOV sources for the same 27 countries. The EU funding tab includes the full series, including government performers. Convert millions of euros to euros in the exported evidence. Keep release flags such as p for provisional, e for estimated, b for a break and d for a differing definition.

Select the latest year before the issue year with a positive TOTAL for every member state. Divide each national amount by the sum of the 27 observations. This produces a simple country weight for research activity at higher education performers. For the separate domestic government-funded share, select the most recent common year with both GOV and TOTAL for every country. Divide GOV by that year's national TOTAL. For the EU27 use the ratio of the two sums. The component sum can differ slightly from Eurostat's estimated area aggregate. This issue uses €92.773B for the 2025 spending base and €63.699B of €83.146B for the 2023 government funding share.

The spending weight supplies context for geographic exposure. These are annual expenditures across funding sources. The CORDIS measure is a subset of programme commitments to a differently defined recipient class. The two sets of country shares can be compared for context. They do not measure a grant penetration rate, supplier exposure or an estimate of company revenue. No annual value is interpolated into a monthly chart. Each run checks for an update and retains the last complete year in the response. Missing countries are never assigned zero.

### 9. Germany, BMFTR institutional funding

[Table 1.2.2](https://www.datenportal.bmftr.bund.de/portal/de/Tabelle-1.2.2.html) · [Semicolon CSV](https://www.datenportal.bmftr.bund.de/portal/de/Tabelle-1.2.2.csv) · EU funding and the German institutional series

Take the published *Insgesamt* amount for each institution. Keep the *Bund* and *Länder* splits to explain funding changes. Read the source date, status, year and unit above the table. Convert nominal millions of euros to euros. Check that each sum of components is within €0.1M of the published total, allowing for independently rounded figures. Retain 2016 onward, when the six lines coexist. Compare the latest adjacent years for which all six have the same basis. IST is actual institutional funding and SOLL is planned funding. The current comparison is 2026 and 2025 plans.

| Fixed institution | Short ID | Research area | Federal project screen |
|---|---|---|---|
| German Cancer Research Center | DKFZ | Cancer | Heidelberg |
| Helmholtz Munich | HMGU | Health and environment | Oberschleißheim |
| Max Delbrück Center | MDC | Molecular medicine | Berlin |
| Helmholtz Centre for Infection Research | HZI | Infection research | Braunschweig |
| German Center for Neurodegenerative Diseases | DZNE | Neurodegeneration | Bonn |
| Berlin Institute of Health | BIH | Translational medicine | No distinct recipient match |

The six rows form a selected group of joint federal and state lines. The figures can include special financing, buildings or one-time capital support. DFG, Max Planck, Helmholtz, Fraunhofer and Leibniz are all-field context in DE budgets. Some of the six centres also sit inside Helmholtz. Do not add those system figures to the six.

### 10. Germany, federal project commitments

[Federal Förderkatalog](https://foerderportal.bund.de/foekat/jsp/StartAction.do?actionMode=list) · Health Institute Funding and DE awards

Use the public detailed search, recipient mode ZE, code prefix `AA%`, with start dates from the first of 48 months. Include ongoing and completed projects. Maintain one temporary session for the search and CSV export. Verify the published result count against the number of rows. The API column in the register is the form address. It needs the fields provided by `foe_request()` in R/national_sources.R.

- Require a unique FKZ, direct project funding (*Direkte Projektförderung*), German recipient country, code beginning AA and a positive amount. Restrict locally to the 48-month window. Use *Laufzeit von* and the full *Anteil des Bundes* once at project start. The value can extend beyond the period.
- The broad screen covers all sectors in the participating federal catalogue. State-only programmes, ordinary institutional support and the wider DFG portfolio sit outside this measure. Omitted or delayed public records can affect the latest window. The catalogue’s minimum 60-day delay runs from approval, which can differ from project start.
- The five-centre subset matches the named legal funding recipient and city in de_lookup.csv. Keep the performing department separate. Legal names are matched exactly after whitespace cleanup. A new name needs review. Count Charité in the broad series and report it separately. Do not treat its awards as BIH grants. A zero for a matched centre means no eligible start. A dash for BIH means there is no separate match.
- The sensitivity calculation subtracts the highest individual federal commitment from each 12-month total, then compares the two remainders. The biggest awards can differ between periods. No amount is removed from the headline.

### 11. France, Direction du Budget

[Budget data catalogue](https://data.economie.gouv.fr/api/explore/v2.1/catalog/datasets) · [2027 operator annex](https://data.economie.gouv.fr/explore/dataset/plf-2027-pap-operateurs-subventions-lfi-n-1-et-plf-n/information/) · FR budgets and FR initial plans

Search the catalogue for operator subsidy tables. Select the latest `plf-YYYY-pap-operateurs-subventions-lfi-n-1-et-plf-n` and obtain the matching detail by operator, initial asset plan and initial spending plan. Each file must reconcile to its own official record count. Paths, dates and checksums are recorded in health_sources.csv. A new annex with missing companion files stops the run until the set is complete.

- Use **crédits de paiement** (CP). Compare the initial finance law (LFI) for N−1 with the original government bill (PLF) for N. Neither is a cash series. The bill remains labelled a proposal even if a later law has passed. Final credits enter this series when the operator annex reports the corresponding LFI. Changes are bill versus law, never portrayed as enacted annual growth.
- Inserm is the programme 172 operating subsidy (SCSP, category 32). INCa, the French National Cancer Institute, has two selected lines, a programme 204 operating subsidy and a programme 172 transfer (title 6). The two indented components are already included in the INCa subtotal. Reconcile each proposed line to the action-level file. The programme 172 ANR and CNRS lines are context only.
- The asset-plan line is investment in each operator’s initial budget (BI) for N−1. Match Inserm, INCa, ANR and CNRS by SIREN. For Inserm the separate payment table reconciles staff, operations with unprogrammed investment, and planned investment with other capital operations to total planned credits. Its categories differ from the asset-plan classification. Do not add them together or treat either measure as orders for scientific instruments.

### 12. France, ANR DGDS awards

[ANR_01 project and partner files](https://www.data.gouv.fr/datasets/anr-01-projets-anr-dos-et-dgds-detail-des-projets-et-des-partenaires) · [Metadata API](https://www.data.gouv.fr/api/1/datasets/60ca2086030c7b7e52e2c02e/) · Health Institute Funding, FR awards and FR labs

Discover the matched DGDS *projets* and *partenaires* files since 2010 by resource title. Require identical release dates after the cutoff and at most 65 days old. Check the download sizes and published checksums. Retain reporting fields only. Join unique partner codes to project decision IDs via `Projet.Code_Decision`. Set the month from the scientific start date, `Projet.T0 scientifique`, independent of call year.

Select partner address country France, financing source ANR, positive `Projet.Partenaire.Aide_allouee.ANR` and an eligible RNSR ID. Count each partner code once, whether coordinator or partner. Count unique project codes and funded units separately. Use the full partner commitment at the start. A lab can participate in several projects. More than one lab can participate in one project. Never assign an entire consortium value to a lab or to its supervising institution. DGPIE and other France 2030 records outside this DGDS file are excluded.

Roll partner amounts up for a separate reconciliation to published project amounts. Retain a flag for missing project amounts and differences over one cent. Retain stated partner amounts. Do not apportion a residual. Unmatched positive amounts, duplicate keys, incomplete source months and missing in-scope partner amounts stop the run. In European grants, filter source to ANR and inspect status. The data folder retains all project and partner rows in the window, including excluded rows. The partner sensitivity test removes one partner award in each year.

### 13. France, active public research units

[Research ministry, active public research units](https://data.enseignementsup-recherche.gouv.fr/explore/dataset/fr-esr-structures-recherche-publiques-actives/information/) · inputs/FR_registry_2026-12-16.csv

Use a fixed registry vintage to compare like institutions. Verify its SHA-256 on each refresh. Keep units formed before 2024 that list scientific domain 5 (biology, medicine and health), including multidisciplinary units. Among 4,760 units, 1,453 qualify. The award measure covers all topics at those units. It does not classify each project as medical. It also omits older units no longer in the active register, new labs, unlinked partners, privately funded work and records lacking an RNSR code. This is a surviving-unit panel with a fixed formation cutoff.

A unit is Inserm-linked if any listed supervising SIRET starts with SIREN 180036048. Require independent agreement with UAI 0755364Y. There are 423 such units. The multiple flag means at least two distinct supervising SIRENs. Shared supervision records are counted once per partner code and once per unit in the lab count. Amounts do not measure payments to Inserm as a legal entity. A deliberate registry rebase requires a new roster version, revised checks and recalculation of every comparison month. The monthly run never replaces the roster automatically.

### 14. Eurostat, government R&D budgets for health

[Eurostat GBARD, gba_nabsfin07](https://ec.europa.eu/eurostat/databrowser/view/gba_nabsfin07/default/table?lang=en) · EU funding and the health budget series

Request annual MIO_EUR observations since 2016. Select health as the socioeconomic objective (NABS07) across all sectors. Retain the TOTAL budget for the health share. Keep medical sciences under general university funds (NABS123) and other general knowledge (NABS133) as separate values. The headline covers a purpose of public budgets and is narrower than all medical research. It has no recipient-sector restriction.

Use the latest adjacent complete years before the issue year for every member state and Eurostat’s EU27_2020 aggregate. Preserve official flags including p for provisional, e for estimated, d for a different definition and b for a series break. The area total is Eurostat’s own estimate where marked e. Missing observations remain blank. European budget growth, country spending weights and grant commitments measure different things.

### How the institute comparisons fit together

Use the same period cutoff across CORDIS, UKRI, German projects and ANR. Amounts remain in original currencies. For CORDIS, take each of the 16 exact country and participant ID pairs in R/national.R. The participant table (`horizon_institutes.csv`) contains the full list. These are selected research organisations and educational institutions in nine countries. The EU27 supplement uses a separate fixed health panel of 27 participants, one in each member state. Some appear in both panels. The starting set emphasizes the six German institute lines where distinct IDs exist, French health and cancer institutions, and major public health or biomedical participants elsewhere. This is a fixed sample with no size ranking. It excludes affiliates with their own IDs. Use all eligible disciplines, the Health subset and each participant’s largest allocation share. Count a signed project once per institution. The same project can appear in multiple rows.

A national grant may support a jointly supervised lab while an EU award goes directly to a legal participant. Compare the direction, size, breadth and sensitivity to large awards within each measure. Avoid any combined euro total or extrapolation to equipment purchases. Health_grants and health_monthly contain overlapping parent and subset rows. Select one ID before aggregating. Horizon_institute_months and horizon_institute_projects retain the 48-month legal participant history and its underlying records. Health_history holds the overlapping measures used by Revisions. Budget status changes receive their own flag even if the euros are unchanged.


### European dates and revision rules

Use the last day of the issue month minus two calendar months as the fixed grant cutoff. Compare the 12 months through that cutoff with the immediately preceding 12 months. In November 2026, the observation windows are October 2025 through September 2026 and October 2024 through September 2025. The CORDIS file members were dated 27 November 2026. UKRI's December release was dated 2 December and Eurostat's update was 7 December. The lag is an editorial choice to reduce the impact of incomplete releases. It cannot eliminate revisions.

Refresh the full 48-month series on each new retrieval date. Plot the latest 24 rolling 12-month year-over-year growth rates on a common percentage axis. Keep grant amounts in native currency and show the full comparison table. Do not add the UK, EU, REC and Health rows. National and supranational sources differ in scope, event and allocation method. The four German and French domestic comparisons use the same grant cutoff and appear in Health Institute Funding. The additional national programmes keep their own dates. The script checks for dates beyond the cutoff, a maximum 63-day release age for both grant sources, missing aggregate months and duplicate keys. Missing releases stop the run for review. This 63-day rule applies to CORDIS and UKRI. The ANR pair uses 65 days. These are release checks chosen for the monitor.

The europe_releases file records release dates and checks. The supporting data includes europe_monthly, europe_countries, eu_country_months, europe_releases, cordis_archive, cordis_allocations, cordis_scope, uk_query_audit, uk_awards, uk_scope, uk_grant_summary and eurostat_herd. All amounts are stored before publication rounding.

**Credits.** Calculations use [European Commission CORDIS](https://cordis.europa.eu/about/legal) and Eurostat, with eligibility filters, aggregation and derived comparisons by the monitor. Contains public sector information from [UKRI Gateway to Research](https://gtr.ukri.org/terms-of-use-for-gtr) licensed under the [Open Government Licence v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/). The publishers have not endorsed these measures.

## Sources 15–20 and 21–45

Sources 15–19 are additional Eurostat extracts on R&D by field, type of cost, institution, funding mode and government health R&D accounts. Source 20 is the Commission's cohesion policy reporting system. Sources 21–45 supply the national programmes outside Germany and France. The German and French programme lines reuse sources 10 and 12. See [EU27_METHODS.md](EU27_METHODS.md) for each definition, country, cut and attribution rule. R/state_sources.R and the R/agency files contain request parameters, file selection, pagination, schema checks and validation logic.

Release log (`eu27_updates.csv`) compares the last two runs in the same output tree. Revisions compares intersecting observations across vintages and includes domestic, Horizon Health, cohesion and Eurostat history. A change in annual reporting coverage merits a review of the comparable-country amounts before interpreting any trend.

## Vintage and controls

The newest four months are requested under a date-specific cache key. A standard refresh can reuse up to 34 older government months from a compatible dated snapshot. Treasury is requested across the full range. PubMed search blocks use the configured terms across the window. Historical metadata and flags carry forward only when the article remains in history and its set of matching searches is unchanged. New and changed records are fetched again. The workflow recomputes grant-to-paper links against the moving grant window.

Each run retains history_source.csv, checks, an evidence manifest and a snapshot checksum. Revisions compares nine US and PubMed measures, 13 monthly European sector and UK measures, domestic grant values and counts, named Horizon participants and overlapping annual budget and Eurostat data with the last saved output. A new period is a new observation, so only overlapping periods contribute to this comparison. The table omits differences no larger than half a cent or an equivalent rounding tolerance. Frozen older observations can miss late changes. Use full_history for a fresh vintage, then preserve both releases. An offline replay uses the source data as saved at the time.

The automatic note cannot assess the economic or clinical meaning of a result. Review the first-page interpretation, selected paper links and any material revisions before external use. Single-site purchase orders, price sheets, policy headlines, company results, financing deals and international tenders remain outside the recurring figures. The country and institute supplements keep annual budgets and expenditures separate from monthly grants. The domestic programme screens mix reporting frequencies. Direct recipient, project and spending measures can cover the same activity. See [data credits](DATA_CREDITS.md) for the source notices.

