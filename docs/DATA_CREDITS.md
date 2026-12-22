# Source credits and distribution notes

Data filenames refer to `output/Current/Support/data/` or the offline example in `example/Current/Support/data/`. Paths to scripts and inputs start at the project root.

The [source register](sources.csv) identifies each series, its public source and the filters used. The institute source inventory (`health_sources.csv`) includes the exact files used for the national supplement, release dates and checksums. The monitor team selected recipients, converted units, applied comparison windows, linked registries and calculated changes. None of the source organisations endorses these calculations.

## France

**Agence nationale de la recherche (ANR)** · [ANR_01, project and partner details](https://www.data.gouv.fr/datasets/anr-01-projets-anr-dos-et-dgds-detail-des-projets-et-des-partenaires) · DGDS files dated 2 December 2026. The database is available under the [Open Database License 1.0](https://opendatacommons.org/licenses/odbl/1-0/). The ANR-derived data in this package are offered under the same ODbL 1.0 terms.

The machine-readable adaptation is provided in the output data folder. It comprises fr_projects.csv.gz, fr_partner_awards.csv.gz, fr_registry.csv, fr_lab_panel.csv, fr_anr_audit.csv and fr_screen.csv, the French and Inserm-linked series in health_grants.csv and health_monthly.csv and the corresponding French project-start rows in health_history.csv. The supplied R/national_sources.R, R/national.R and R/national_audit.R show how to reproduce the transformations. The input roster is included. Keep the ANR attribution, licence link and access to the adapted data or reproducible changes with public use. This notice concerns the ANR-derived database. Other sources retain their own terms.

**Ministère chargé de l’Enseignement supérieur et de la Recherche** · [RNSR, active public research units](https://data.enseignementsup-recherche.gouv.fr/explore/dataset/fr-esr-structures-recherche-publiques-actives/information/) · 16 December 2026 release, selected institutional fields. **Direction du Budget** · [Operator subsidy annex](https://data.economie.gouv.fr/explore/dataset/plf-2027-pap-operateurs-subventions-lfi-n-1-et-plf-n/information/) and action detail dated 9 November 2026, initial-budget tables dated 24 November 2026. Both sources use the [Licence Ouverte 2.0](https://www.etalab.gouv.fr/wp-content/uploads/2017/04/ETALAB-Licence-Ouverte-v2.0.pdf).

## Germany

**Bundesministerium für Forschung, Technologie und Raumfahrt** · [Datenportal table 1.2.2, joint institutional funding](https://www.datenportal.bmftr.bund.de/portal/de/Tabelle-1.2.2.html), special evaluation updated 2 June 2026, [Datenlizenz Deutschland – Namensnennung – Version 2.0](https://www.govdata.de/dl-de/by-2-0). Changes include a selected period, institute panel, English labels, euro conversion, aggregation and growth comparisons.

**Federal Förderkatalog** · [Public catalogue](https://foerderportal.bund.de/foekat/jsp/StartAction.do?actionMode=list) · AA project search and CSV export retrieved 19 December 2026. Use the public FKZ references and retain the source credit. The institutional table licence above applies to the BMFTR table.

## European Commission and the UK

**European Commission, CORDIS** · [Horizon Europe archive](https://cordis.europa.eu/data/cordis-HORIZONprojects-csv.zip), 27 November 2026 · [Reuse terms](https://cordis.europa.eu/about/legal). **Eurostat** · [rd_e_gerdfund](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdfund/default/table?lang=en) and [gba_nabsfin07](https://ec.europa.eu/eurostat/databrowser/view/gba_nabsfin07/default/table?lang=en). These are calculations using data from Eurostat, extracted on 18–19 December 2026. Retain estimation, provisional and break flags.

Contains public sector information from [UKRI Gateway to Research](https://gtr.ukri.org/terms-of-use-for-gtr), release of 2 December 2026, licensed under the [Open Government Licence v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).

## EU27 edition

European Commission and Eurostat. The additional series are [R&D by field](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdsc/default/table?lang=en), [cost](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdcost/default/table?lang=en), [institution](https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdins/default/table?lang=en), [funding mode](https://ec.europa.eu/eurostat/databrowser/view/gba_fundmod/default/table?lang=en) and [government health R&D expenditure](https://ec.europa.eu/eurostat/databrowser/view/gov_10a_exp/default/table?lang=en). European Commission, DG REGIO, [Cohesion Open Data, 2021–27 finances by category](https://cohesiondata.ec.europa.eu/d/3git-md5z). The authors selected countries and categories, matched consecutive years and calculated reported totals, shares and changes. See the common file list (`eu27_files.csv`) for the retrieval dates and checksums.

The [country methods](EU27_METHODS.md) name each contributing agency, statistical office, ministry or reporting body. The [domestic programme register](national_dictionary.csv) supplies the source URL, endpoint and definition. The national inventory (`national_files.csv`) identifies the files and API responses for the 25 additional states. German and French data use the institute inventory above. For Cyprus, credit the Research and Innovation Foundation and [OpenAIRE Graph](https://graph.openaire.eu/) for the indexed projects. Its coverage is partial. For the Netherlands, retain the [NWOpen data reference](https://doi.org/10.5281/zenodo.14918287).

Keep publisher names, release years and the distinction between reported and calculated amounts. Source owners retain their respective terms. Access to a public API does not establish permission to redistribute the underlying records. Review the applicable source terms before distributing the data package or the workbooks externally. The supporting tables are for internal review. Retain required attribution and licence notices with public summaries.

## United States and publication records

The source files cover the U.S. Treasury Monthly Treasury Statement, NIH RePORTER, PubMed via NCBI E-utilities, NSF Award Search and USAspending. The [calculation rules](METHODS.md) give their source links. Keep the paper links with the study summaries. Article titles and other original material can have separate rights. The snapshot and exports do not include article abstracts or full text. Keep the working cache private. See the [NCBI policies and copyright notice](https://www.ncbi.nlm.nih.gov/home/about/policies/).

These release dates apply to the supplied issue. For a later publication use its source register, file inventory and retrieval dates.

