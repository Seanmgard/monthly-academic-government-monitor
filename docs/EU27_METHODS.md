# EU27 research funding | Reference methods

Data filenames refer to `output/Current/Support/data/` or the offline example in `example/Current/Support/data/`. Paths to scripts and inputs start at the project root.

Use the [RStudio workflow](../README.md) to rebuild an issue. Definitions below describe the November 2026 edition. Quantities refer to research budgets, grant commitments, projects and research spending. The scope covers 27 member states, with the UK kept separate. The data do not identify which suppliers secured a purchase.

## What changes each month

| Measure | Date rule | How to read it |
|---|---|---|
| Horizon Health | Refresh 48 months of EC signatures. Show the 12 months ending two months before the issue month versus the prior 12. | Compare EU allocations by recipient sector, institution and country. Monitor values, project counts and recipient breadth together. |
| Eurostat | Request every month. Use the latest eligible annual observations, retaining status codes. | Recheck any correction to earlier years. Keep missing, suppressed and observed zero separate. |
| Cohesion funds | Use the latest two reporting cycles through the issue month with all 27 states. | Subtract cumulative eligible costs across cycles. A negative change may reflect reprogramming or revisions. |
| Domestic programmes | Check each source on refresh. Use one fixed primary series per state, plus 11 other series. | Preserve local currency and the event year, quarter, call or 12-month window. A call ceiling can be a leading indicator only. |
| Domestic institutional links | Refresh exact recipient, budget and project keys. | Keep recipient funding separate from linked project value. Look at the matched period and programme period together. |

The **Release log** compares 49 rows across successive runs in the same output directory. Read First observation as the baseline. New period advances the observation window. Revised changes an existing value. Basis changed, Coverage changed or Older period requires checking the source before using any difference. Unavailable and Restored track gaps. Unchanged describes a matching headline value and period, even when a historical observation in Revisions changed. Compare approved snapshots if several test runs intervene.

## Comparable data for every member state

### Signed Horizon Europe Health allocations

Download the [Commission's full CORDIS archive](https://cordis.europa.eu/data/cordis-HORIZONprojects-csv.zip). The [core methods](METHODS.md) describe the joins. Take positive participant netEcContribution from education establishments (HES) and research organisations (REC) on projects in legal basis HORIZON.2.1 or its descendants. Keep participants in the 27 member states. The date is ecSignatureDate, and geography follows the participant's registered country. Keep one row per project, legal participant ID and order number. Sum eligible participant amounts once. Count distinct legal recipients and projects over the entire period. A project can involve several states.

The 27 country totals include all qualifying legal participants. The 27 fixed examples in inputs/EU27_institutions.csv illustrate specific medical research bodies. They cover one organisation per country and remain fixed even if a different institution becomes the largest recipient. Use the full Grant recipients tab for all education and research organisations in the 48-month universe, including those with no Health award. The all-field HES series and the Health series overlap. Never add them.

### Eurostat annual sources

The labels cover performers as well as funders. GOV as a source means domestic government financing. GOV as a performer means work conducted by government organisations. Higher education also includes non-government universities. Use the EU grouping as a geographic classification only. Financial amounts in MIO_EUR are multiplied by one million for the evidence files. Each amount remains nominal.

| Source | Retained series and annual rule |
|---|---|
| [rd_e_gerdfund](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdfund/default/table?lang=en) | HES and GOV performers by funding sector. The domestic government share equals total GOV funding to those two sectors divided by their total expenditure for the same year. Use the latest year with all components reported by all 27 countries. Use the latest complete year separately for the all-source total. |
| [gba_nabsfin07](https://ec.europa.eu/eurostat/databrowser/view/gba_nabsfin07/default/table?lang=en) | NABS07 health objective, with TOTAL, NABS123 and NABS133 retained separately. Show the last complete year in the EU comparison. Match adjacent years and retain the published EU aggregate in the budget detail. |
| [rd_e_gerdsc](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdsc/default/table?lang=en) | FORD3 medical and health sciences and FORD1 natural sciences, separately for HES and GOV. Add the two performers only when both are observed. Medical science expenditure and the health objective cover different populations. |
| [rd_e_gerdcost](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdcost/default/table?lang=en) | CAP_INSTRM instruments and equipment and the broader CAP capital measure. All disciplines and funding sources. Never add CAP_INSTRM to CAP. These are R&D capital costs and omit recurrent lab supply purchases. |
| [rd_e_gerdins](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdins/default/table?lang=en) | HEST_UNIHOS university hospitals and HEST_UNIRI university research institutes, plus GOV_CTL, GOV_REG and GOV_NPI. These are subsets of performer totals and can be sparsely reported. |
| [gba_fundmod](https://ec.europa.eu/eurostat/databrowser/view/gba_fundmod/default/table?lang=en) | All-field government R&D budgets split by institutional funding INST and project funding PRJ. Keep the total as a separate reported value. |
| [gov_10a_exp](https://ec.europa.eu/eurostat/databrowser/view/gov_10a_exp/default/table?lang=en) | COFOG GF0705 health R&D, general government S13. TE total expenditure includes components such as P51G gross fixed capital formation and P2 intermediate consumption. Use the latest prior year with at least 24 states reporting TE. Record coverage. |

The reference year for detailed medical and equipment comparisons is the common financing year. In this issue, 25 countries reported both medical components and 17 reported both equipment components in 2023. Totals for those subsets must carry the number of reporters. Coverage by year includes growth for matched country pairs in consecutive years. EU reporting shows the latest year for each country and indicator. Country years can differ. Reported flags such as e, p, b and d identify estimates, provisional data, breaks and differing definitions.

### Cohesion policy investment

Use [DG REGIO dataset 3git-md5z](https://cohesiondata.ec.europa.eu/d/3git-md5z) for 2021–27. Filter the intervention field dimension, ERDF and JTF, to codes 004, 008 and 012 for fixed investment, intangible investment and research activities at public research centres and higher education. Include all disciplines. Retain the programme CCI, priority, specific objective, region category and fund. Check each cycle, country and intervention field against a separate grouped API response.

Selected operations and declared expenditure are cumulative, including national financing. Use the change between reported dates. The two columns can cover the same underlying costs. Do not add them. Keep EU and total planned financing separate from selected costs. B flags data carried from an earlier reference period, R marks review status and an asterisk identifies a flag in the earlier comparator. October 2026 includes 15 carried lines and one under review.

## National programmes

The full directory includes a public source page, request location, frequency and filter for each of the 38 series. National detail uses only the primary row for each country, including when a pull fails. A supplementary gap leaves a blank with a reason. The mandatory German, French and common European inputs retain their stricter validation. No alternate programme silently replaces a failed source.

Four primary series use a rolling year, Lithuania uses cumulative quarters and 22 primary series have an annual, budget or call period. Compare the exact preceding year, quarter or rolling window in the same currency. A nonpositive base suppresses growth. Exclude the current calendar year from the Dutch, Polish, Portuguese, Irish and Cypriot comparable series. Exclude Ireland's incomplete 2024 start and require records in every quarter for Cyprus. That test does not guarantee full Cypriot coverage.

| Country | Programme and source | Period in this issue | Event and selection rule |
|---|---|---|---|
| Austria | [Austrian Science Fund](https://www.fwf.ac.at/en/discover/open-api) · AT_FWF | 2026-09 EUR | Approval date. Positive funding for Human Medicine, Health Sciences. Full project value including other tags. Exclude withdrawn projects. |
| Belgium | [BELSPO · MERI](https://meri.belspo.be/site/gbard_en.stm) · BE_HEALTH | 2024 EUR | Final budget. Tables 2.2 to 7.2. NABS 07 current prices. Sum five authorities, check against national total. Exclude initial years marked i. |
| Bulgaria | [Bulgarian Academy of Sciences](https://www.bas.bg/?page_id=280) · BG_BAS | 2025 BGN | Original budget. Original state transfer to BAS in its annual report. Exclude later amendments. Require identical currency for comparison. |
| Croatia | [Croatian Science Foundation](https://hrzz.hr/en/funding/project-database/) · HR_IP | 2026 EUR | Call year. IP projects tagged Biomedicine and health sciences. Full project value. Includes mixed disciplines and all recorded statuses. |
| Cyprus | [RIF via OpenAIRE](https://graph.openaire.eu/) · CY_RIF | 2024 EUR | Start year. Partial index of RIF projects. Positive EUR funding. Use years with records in all four quarters and keep incomplete years in detail. |
| Czechia | [IS VaVaI · CEA](https://www.isvavai.cz/opendata) · CZ_CORE | 2026 CZK | Assigned. CEA recipient file. Ministry MZ0, VOZV institutional development, PRI assigned support. Czech organisations. |
| Denmark | [Statistics Denmark](https://api.statbank.dk/v1/data/FOUOFF09/JSONSTAT?lang=en&SEKTOR=1000,1100,1200&VIDOMR=30&FINANSKILDE=*&Tid=*) · DK_MED | 2025 DKK | External funds. FOUOFF09. Public research survey, medical and health sciences. Research boards, other government and other public external sources. |
| Estonia | [Estonian Research Council](https://etag.ee/en/research-info/statistics/competition-based-research-grants/) · EE_ETAG | 2025 EUR | First-year funds. Table 8 by host. Funding in the specified year on newly awarded grants. Blank amounts excluded. Check against published totals. |
| Finland | [Vipunen](https://vipunen.fi/en-gb/) · FI_RCF | 2024 EUR | Final accounts. Research Council of Finland grant income at Finnish universities in final standalone accounts. Exclude provisional and consolidated accounts. |
| France | [ANR · DGDS](https://www.data.gouv.fr/datasets/anr-01-projets-anr-dos-et-dgds-detail-des-projets-et-des-partenaires) · FR_ANR | 2026-09 EUR | Start date. Positive ANR shares for partners at French biology, medicine and health units. Fixed RNSR roster. Joint laboratories included. |
| Germany | [Federal Förderkatalog](https://foerderportal.bund.de/foekat/jsp/StartAction.do?actionMode=list) · DE_FK | 2026-09 EUR | Start date. AA health research prefix. Positive direct federal funding at domestic recipients across all sectors. Full grant per FKZ. |
| Greece | [EKT](https://metrics.ekt.gr/en/gbard) · EL_ORD | 2024 EUR | Preliminary. Headline box for institutional R&D from the ordinary budget. Conflicting total on the same page. Do not combine components. |
| Hungary | [NKFIH](https://nkfih.gov.hu/palyazoknak/tamogatott-projektek) · HU_NKKP | 2026 HUF | Call year. Awarded HUF for STARTING, ADVANCED and EXCELLENCE. Other calls excluded. Recent decisions can change. |
| Ireland | [Research Ireland](https://data.gov.ie/dataset/research-ireland-grant-commitments) · IE_RI | 2025 EUR | Start year. Award Amount on Research Ireland commitments by actual start year, including negative entries. Exclude partial inaugural 2024 from comparisons. |
| Italy | [MUR · FFO](https://www.mur.gov.it/it/aree-tematiche/universita/programmazione-e-finanziamenti/finanziamenti) · IT_VQR | 2026 EUR | Allocation. Ordinary financing fund. Table 1 column 9, research quality component. Validate institution rows against A+B+C. |
| Latvia | [Latvia CSB](https://data.stat.gov.lv/pxweb/en/OSP_PUB/START__IZG__ZP__ZPR/ZPR070/) · LV_HLTH | 2025 EUR | Budget. ZPR070 NABS 07. Higher education and government performers only. Check against the full national release. Overlaps Eurostat. |
| Lithuania | [Research Council of Lithuania](https://lmt.lrv.lt/lt/administracine-informacija/biudzeto-vykdymo-ataskaitu-rinkiniai/) · LT_LMT | 2026Q3 EUR | YTD spending. Consolidated 2+3 total expenditure, used column, including administration. Match equivalent year-to-date quarters. |
| Luxembourg | [Luxembourg FNR](https://www.fnr.lu/) · LU_CORE | 2025 EUR | Final call. CORE lead funding commitments in the latest two final calls. Keep the preliminary announcement separate. |
| Malta | [Malta NSO](https://nso.gov.mt/research_and_development/) · MT_MED | 2024 EUR | Expenditure. Annual release, Table 4. Medical and health sciences. Higher education and government, all sources. Overlaps Eurostat. |
| Netherlands | [NWO · NWOpen](https://doi.org/10.5281/zenodo.14918287) · NL_NWO | 2025 EUR | Reporting year. Sum disclosed award_amount by reporting_year. Unreported values excluded. Main affiliation does not receive an attributed share. |
| Poland | [RAD-on · POL-on](https://radon.nauka.gov.pl/dane/projekty) · PL_NCN | 2025 PLN | Grant year. NCN grantDate and nationalFunds. NZ1 to NZ9 includes agriculture. One amount per project reference. Omit conflicting amounts or years. |
| Portugal | [FCT](https://www.fct.pt/sobre/a-fct-em-numeros/projetos-de-id/) · PT_FCT | 2025 EUR | Approval year. Medical and health sciences. Approved project funding by approval year. Proposer identifies the project, not an allocation to a partner. |
| Romania | [UEFISCDI](https://uefiscdi.gov.ro/proiecte-de-cercetare-exploratorie-pce) · RO_PCE | 2026 RON | Call ceiling. PCE call budget in RON. A maximum envelope. No value assumed for grants, payments or previous calls. |
| Slovakia | [APVV](https://www.apvv.sk/databaza-financovanych-projektov.html) · SK_VV | 2023 EUR | Call year. Medical science field in published general VV calls. Publication can lag. A call with no rows is unavailable. |
| Slovenia | [ARIS · SiRID](https://pxweb.aris-rs.si/pxweb/en/SiRIData/SiRIData__01_Znanost__01_Financiranje/SiRID-0038.px/) · SI_ARIS | 2025 EUR | Actual funding. SiRID-0038. All reported recipient rows, excluding aggregate code 0. Verify against published total. Oncology Institute Ljubljana is a subset. |
| Spain | [ISCIII · BDNS](https://www.infosubvenciones.es/bdnstrans/GE/es/concesiones) · ES_AES | 2026-09 EUR | Award date. Annual Strategic Action in Health calls only. Positive grant decisions by fechaConcesion. Exclude subcalls. Pending calls can change the result. |
| Sweden | [Swecris · VR](https://www.vr.se/english/swecris/swecris-api.html) · SE_VR | 2026 SEK | Scheduled. Swedish Research Council, fundingAmountSek by project year. Exact duplicates removed. Karolinska subset verified against organisation feed. |

### Additional series

| Country | Programme and source | Period in this issue | Event and selection rule |
|---|---|---|---|
| Belgium | [BELSPO · MERI](https://meri.belspo.be/site/gbard_en.stm) · BE_PLAN | 2025 EUR | Initial budget. Same five authorities, only initial-year columns marked i. Never linked to final series for growth. |
| Belgium | [BELSPO · MERI](https://meri.belspo.be/site/gbard_en.stm) · BE_SCI | 2023 EUR | Final budget. O&O component of Dotation Sciensano, final article series since 2019. The detailed vintage can lag national data. |
| Belgium | [BELSPO · MERI](https://meri.belspo.be/site/gbard_en.stm) · BE_SCI_I | 2024 EUR | Initial budget. O&O component of Dotation Sciensano, initial-year suffix i only. |
| Czechia | [IS VaVaI · CEA](https://www.isvavai.cz/opendata) · CZ_USED | 2025 CZK | Reported use. Same CEA recipient file and MZ0 VOZV development support. CER-1 reported use. Keep separate from PRI. |
| Czechia | [IS VaVaI · CEP](https://www.isvavai.cz/opendata) · CZ_MZ | 2026-09 CZK | Start date. State support over the full MZ0 project. Reconcile every participant amount including foreign partners to the project. |
| Denmark | [Statistics Denmark](https://api.statbank.dk/v1/data/FOUOFF07/JSONSTAT?lang=en&FAGET=600,640&DRIFT1=210,220&Tid=*) · DK_CAP | 2025 DKK | Expenditure. FOUOFF07. Medical and health sciences, capital expenditure in the public research survey. All sources. |
| Denmark | [Statistics Denmark](https://api.statbank.dk/v1/data/FOUBUD1/JSONSTAT?lang=en&FORSKFORMAAL=070,143&SEKTOR=*&BEVILLING1=1&Tid=*) · DK_BUD | 2026 DKK | Appropriation. FOUBUD1. Central government appropriation by sector. Disease objective 070. |
| Greece | [EKT](https://metrics.ekt.gr/en/gbard) · EL_PIP | 2024 EUR | Preliminary. Public investment programme box only. Published total conflict and 2023 series break. No inferred residual. |
| Luxembourg | [Luxembourg FNR](https://www.fnr.lu/) · LU_PRE | 2026 EUR | Preliminary. Preliminary CORE call funding. No comparison to final results. |
| Malta | [Malta NSO](https://nso.gov.mt/research_and_development/) · MT_EQUIP | 2024 EUR | Expenditure. Table 3. Instruments and equipment, higher education and government. All fields and sources. Overlaps Eurostat. |
| Sweden | [Swecris · Forte](https://www.vr.se/english/swecris/swecris-api.html) · SE_FORTE | 2026 SEK | Scheduled. Forte health, working life and welfare funding. Project-year amounts after exact deduplication. Scheduled, not paid. |

## Named institutions

The country examples are a fixed editorial sample of health research organisations, university hospitals and education establishments. Holding the participant ID constant avoids rotating winners into the sample. Match an institution to a domestic release only through the declared exact name, identifier or budget item. Full domestic projects can benefit several partners. The latest match can predate the programme release. A blank domestic match describes this search and says nothing about the institution's actual funding from other sources.

| Country | Horizon example | Legal participant ID | Domestic treatment |
|---|---|---|---|
| Austria | Medical University of Vienna | 999989976 | Linked · Full approved funding for health-tagged FWF projects led from the institution. The host may share it. |
| Belgium | Sciensano | 906160809 | Direct · R&D component of the final subsidy. The detailed article vintage can lag the national total. |
| Bulgaria | Medical University of Varna | 999506431 | No fixed domestic match |
| Croatia | Inst. for Medical Research, Zagreb | 998300333 | Linked · Biomedicine and health IP projects. Full project amount in the latest populated institute call. |
| Cyprus | Cyprus Cancer Research Institute | 897541001 | No fixed domestic match |
| Czechia | St Anne’s Univ. Hospital Brno | 994491822 | Direct · Assigned institutional development funding from the Health Ministry. VOZV, PRI. |
| Denmark | Statens Serum Institut | 999937402 | No fixed domestic match |
| Estonia | Tartu University Hospital | 999518556 | No fixed domestic match |
| Finland | Finnish Inst. for Health and Welfare | 996697893 | No fixed domestic match |
| France | Inserm | 999997833 | Direct · Programme 172 operating support. Enacted LFI only. See the separate budget comparison for the later proposal. |
| Germany | German Cancer Research Center | 999990073 | Direct · Federal and state institutional support from BMFTR table 1.2.2. Compare the same budget status. |
| Greece | Hellenic Pasteur Institute | 999461714 | No fixed domestic match |
| Hungary | National Institute of Oncology | 991549909 | No fixed domestic match |
| Ireland | Royal College of Surgeons in Ireland | 999867368 | Direct · Research Ireland commitments at this research body by actual start year. Two explicit RCSI name variants. |
| Italy | Istituto Superiore di Sanità | 999978821 | No fixed domestic match |
| Latvia | Rīga Stradiņš University | 999843118 | No fixed domestic match |
| Lithuania | Lithuanian Univ. of Health Sciences | 972782446 | No fixed domestic match |
| Luxembourg | Luxembourg Institute of Health | 998331858 | No fixed domestic match |
| Malta | CRIHM Foundation | 876830725 | No fixed domestic match |
| Netherlands | RIVM | 999991431 | Linked · Disclosed amount for awards with this exact main applicant affiliation. No partner allocation assumed. |
| Poland | Medical University of Gdańsk | 999880754 | Linked · Full NCN life-science project amounts with a single reported leader UUID and one unambiguous funding amount. |
| Portugal | Instituto Ricardo Jorge | 998308190 | Linked · Full FCT medical and health project amount where the institute is the proponent. |
| Romania | Carol Davila University | 999875613 | No fixed domestic match |
| Slovakia | Biomedical Research Center, SAS | 918583890 | Linked · Full medical VV projects of the centre and the five explicitly listed departments. |
| Slovenia | Institute of Oncology Ljubljana | 986222475 | Direct · Actual funding for organisation 302. The amount is part of the ARIS total. |
| Spain | Instituto de Salud Carlos III | 999507886 | No fixed domestic match |
| Sweden | Karolinska Institutet | 999978530 | Linked · VR project-year schedule for the organisation filter. Do not interpret this as a payment. |

## Audit trail

The separate EU workbook contains the country comparisons. Source values and exclusions remain in the data directory. Keep these files with the archived snapshot and consult the [credits](DATA_CREDITS.md) before distributing source material.

- **Definitions** · [All public sources](sources.csv) · [Country screens](national_dictionary.csv) · Institution keys (`local_keys.csv`)
- **Retrieval** · Common files (`eu27_files.csv`) · Institute files (`health_sources.csv`) · Country downloads (`national_files.csv`) · Availability (`national_status.csv`)
- **National evidence** · All programmes (`national_comparisons.csv`) · Primary series (`national_countries.csv`) · Filter checks (`national_filters.csv`) · Records (`national_data.csv.gz`) · Reported periods (`national_history.csv`)
- **Institutional evidence** · Fixed examples (`health_examples.csv`) · National Horizon amounts (`health_country_totals.csv`) · Allocations (`health_participants.csv`) · Domestic links (`local_institutes.csv`)
- **Context** · Annual Eurostat values (`eu27_values.csv`) · Coverage by year (`eu27_pairs.csv`) · Cumulative costs (`cohesion_cycles.csv`) · Programmes (`cohesion_programmes.csv`)
- **Checks** · Release log (`eu27_updates.csv`) · Controls (`validation.csv`) · Checksums (`manifest.csv`)
