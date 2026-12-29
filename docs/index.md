# dbparser

[![CRAN_Status_Badge](http://www.r-pkg.org/badges/version/dbparser)](https://cran.r-project.org/package=dbparser)
[![JOSS
Paper](https://joss.theoj.org/papers/3212f2fb07013b8fb1cec499bb9e8381/status.svg)](https://joss.theoj.org/papers/10.21105/joss.09950)
[![rOpenSci
Peer-Reviewed](https://badges.ropensci.org/347_status.svg)](https://github.com/ropensci/software-review/issues/347)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.18608628.svg)](https://doi.org/10.5281/zenodo.18608628)
[![codecov](https://codecov.io/gh/ropensci/dbparser/branch/master/graph/badge.svg)](https://app.codecov.io/gh/ropensci/dbparser)
[![metacran
downloads](https://cranlogs.r-pkg.org/badges/grand-total/dbparser)](https://cran.r-project.org/package=dbparser)
[![CII Best
Practices](https://bestpractices.coreinfrastructure.org/projects/3311/badge)](https://bestpractices.coreinfrastructure.org/projects/3311)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html)

## Overview

`dbparser` is an [rOpenSci](https://ropensci.org/) peer-reviewed R
package that parses and integrates major pharmacological databases into
standardized, analysis-ready R objects called `dvobject`s (drugverse
objects).

Pharmacological databases use incompatible formats and structures,
forcing researchers to write custom parsing scripts — a process that
consumes 60–80% of analysis time. `dbparser` eliminates this bottleneck
with unified parsing functions, chainable merge operations, and a
consistent output structure that enables reproducible, cross-database
analyses.

With recent updates, `dbparser` has evolved into an **integration
engine**, allowing you to merge mechanistic data (DrugBank) with
real-world phenotypic data (OnSIDES) and drug-drug interaction risks
(TWOSIDES).

## Installation

\
`# From CRAN (stable)`\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"dbparser"``)`\
\
`# From GitHub (development)`\
`# install.packages("pak")`\
`pak``::`[`pak`](https://pak.r-lib.org/reference/pak.html)`(``"ropensci/dbparser"``)`

## Supported Databases

| Parser | Source | Reads | Tables returned | Licence of the source data | Since |
|----|----|----|----|----|----|
| [`parseDrugBank()`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md) | [DrugBank](https://go.drugbank.com/) | The full database XML, or the zip it comes in | `drugs`; with options also `salts`, `products`, `references`, `cett` | not stated | 2.0.0 |
| [`parseOnSIDES()`](https://docs.ropensci.org/dbparser/reference/parseOnSIDES.md) | [OnSIDES](https://github.com/tatonetti-lab/onsides) | A folder with `product_label.csv`, `product_adverse_effect.csv`, `product_to_rxnorm.csv`, `vocab_meddra_adverse_effect.csv`, `vocab_rxnorm_ingredient.csv`, `vocab_rxnorm_product.csv`, `vocab_rxnorm_ingredient_to_product.csv`, optionally `high_confidence.csv` | One table per file: `product_label`, `product_adverse_effect`, `product_to_rxnorm`, `vocab_meddra_adverse_effect`, `vocab_rxnorm_ingredient`, `vocab_rxnorm_product`, `vocab_rxnorm_ingredient_to_product`, optionally `high_confidence` | CC-BY-4.0 | 2.2.1 |
| [`parseTWOSIDES()`](https://docs.ropensci.org/dbparser/reference/parseTWOSIDES.md) | [TWOSIDES](https://nsides.io/) | `TWOSIDES.csv.gz` | `drug_drug_interactions` | not stated | 2.2.1 |
| [`parseHPO()`](https://docs.ropensci.org/dbparser/reference/parseHPO.md) | [Human Phenotype Ontology](https://hpo.jax.org/), as distributed by [Harmonizome](https://maayanlab.cloud/Harmonizome/) | `gene_attribute_edges.txt`, plain or gzip-compressed | `associations`, `genes`, `phenotypes` | CC-BY-NC-SA-4.0 | 2.3.0 |
| [`parseHGNC()`](https://docs.ropensci.org/dbparser/reference/parseHGNC.md) | [HGNC](https://www.genenames.org/) | `hgnc_complete_set.txt`, optionally `withdrawn.txt` | `gene`, `gene_name`, `withdrawn` | CC0-1.0 | 2.3.0 |
| [`parseHealthCanadaDPD()`](https://docs.ropensci.org/dbparser/reference/parseHealthCanadaDPD.md) | [Health Canada Drug Product Database](https://www.canada.ca/en/health-canada/services/drugs-health-products/drug-products/drug-product-database/what-data-extract-drug-product-database.html) | `allfiles.zip`, `allfiles_ap.zip`, `allfiles_ia.zip`, `allfiles_dr.zip` (or their unzipped folders) and `inactive.zip` | `drug_product`, `active_ingredients`, `companies`, `form`, `packaging`, `pharmaceutical_std`, `route`, `schedule`, `status`, `therapeutic_class`, `veterinary_species`, `biosimilars`, `inactive_products` | OGL-Canada-2.0 | 2.3.0 |
| [`parseOpenFDA()`](https://docs.ropensci.org/dbparser/reference/parseOpenFDA.md) | [openFDA](https://open.fda.gov/) | `drug-drugsfda-0001-of-0001.json.zip`, `drug-ndc-0001-of-0001.json.zip` (or the unzipped JSON) | `drugsfda_application`, `drugsfda_product`, `drugsfda_active_ingredient`, `drugsfda_submission`, `drugsfda_submission_property_type`, `drugsfda_application_doc`, `drugsfda_openfda`, `ndc_product`, `ndc_active_ingredient`, `ndc_route`, `ndc_pharm_class`, `ndc_packaging`, `ndc_openfda` | CC0-1.0 | 2.3.0 |
| [`parseOpenTargets()`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md) | [Open Targets Platform](https://platform.opentargets.org/) | One folder per dataset of parquet files, as [`downloadOpenTargets()`](https://docs.ropensci.org/dbparser/reference/downloadOpenTargets.md) saves them (datasets listed by [`opentargets_datasets()`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md)) | One table per dataset, plus a child table per array column (e.g. `drug_molecule_tradeNames`, `transcript_exons`) | CC0-1.0 (drug tables come from ChEMBL, CC-BY-SA-3.0) | 2.4.0 |
| [`parseChEMBL()`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md) | [ChEMBL](https://www.ebi.ac.uk/chembl/) | `chembl_<n>.db`, or the `chembl_<n>_sqlite.tar.gz` it comes in | `molecule_dictionary`, `molecule_hierarchy`, `molecule_synonyms`, `compound_structures`, `drug_mechanism`, `drug_warning`, `drug_warning_country`, `target_dictionary`, `target_components`, `component_sequences`, `component_class`, `protein_classification` | CC-BY-SA-3.0 | 2.4.0 |

Each source keeps its own licence; check its terms before use. “Not
stated” means the source’s own pages give no licence for the data; every
parsed object records the source’s licence, terms page and requested
citation (see
[`get_source_metadata()`](https://docs.ropensci.org/dbparser/reference/get_source_metadata.md)).

**Sample data.** The Open Targets and ChEMBL parsers have no sample
files inside dbparser. Small extracts of Open Targets 26.12 and ChEMBL
37, with their own licences, are in the `dbparser.data` package, on
r-universe rather than CRAN:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"dbparser.data"``,`\
`                 repos ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"https://interstellar-sci.r-universe.dev"``, `[`getOption`](https://rdrr.io/r/base/options.html)`(``"repos"``)``)``)`\
`dbparser.data``::`[`dbparser_data_path`](https://rdrr.io/pkg/dbparser.data/man/dbparser_data_path.html)`(``"chembl"``, ``"chembl_37_sample.db"``)`

The DrugBank XML is downloaded from
[DrugBank](https://go.drugbank.com/releases/latest) with a free
[account](https://go.drugbank.com/public_users/sign_up); versions 5.1.0
through 5.1.12 have been tested. If you find errors with any DrugBank
version, please submit an
[issue](https://github.com/ropensci/dbparser/issues).

**Tutorials:** [Getting
started](https://docs.ropensci.org/dbparser/articles/getting_started.html),
and the worked examples on
[DrugBank](https://docs.ropensci.org/dbparser/articles/dbparser.html),
[integrated
pharmacovigilance](https://docs.ropensci.org/dbparser/articles/drugbank_nside.html),
[HPO target
phenotypes](https://docs.ropensci.org/dbparser/articles/hpo_target_phenotypes.html),
[Open
Targets](https://docs.ropensci.org/dbparser/articles/opentargets.html)
and [ChEMBL](https://docs.ropensci.org/dbparser/articles/chembl.html).

## Quick Start

### Parse a Single Database

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
\
`# Parse DrugBank`\
`drugbank_db`` ``<-`` `[`parseDrugBank`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md)`(``"data/drugbank.xml"``)`\
\
`# Parse OnSIDES`\
`onsides_db`` ``<-`` `[`parseOnSIDES`](https://docs.ropensci.org/dbparser/reference/parseOnSIDES.md)`(``"data/onsides/"``)`\
\
`# Parse TWOSIDES`\
`twosides_db`` ``<-`` `[`parseTWOSIDES`](https://docs.ropensci.org/dbparser/reference/parseTWOSIDES.md)`(``"data/TWOSIDES.csv.gz"``)`

### Integration Pipeline

The power of `dbparser` lies in its ability to chain parsers and mergers
together. Here is how you can build a complete pharmacovigilance
dataset:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`\
\
`# 1. Parse the raw databases`\
`drugbank_db`` ``<-`` `[`parseDrugBank`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md)`(``"data/drugbank.xml"``)`\
`onsides_db``  ``<-`` `[`parseOnSIDES`](https://docs.ropensci.org/dbparser/reference/parseOnSIDES.md)`(``"data/onsides/"``)`\
`twosides_db`` ``<-`` `[`parseTWOSIDES`](https://docs.ropensci.org/dbparser/reference/parseTWOSIDES.md)`(``"data/TWOSIDES.csv.gz"``)`\
\
`# 2. Build the Integrated Knowledge Graph`\
`#    DrugBank serves as the hub. Chain the merges.`\
`final_db`` ``<-`` ``drugbank_db`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`merge_drugbank_onsides`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_onsides.md)`(``onsides_db``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`merge_drugbank_twosides`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_twosides.md)`(``twosides_db``)`\
\
`# 3. Analyze Results`\
[`head`](https://rdrr.io/r/utils/head.html)`(``final_db``$``integrated_data``$``drug_drug_interactions``)`

For a detailed case study, see the [Integrated Pharmacovigilance
Vignette](https://docs.ropensci.org/dbparser/articles/drugbank_nside.html).

## The dvobject Structure

Every parser returns a `dvobject`: a named list of tibbles (DrugBank’s
are nested in lists by section), with a `source_metadata` record of the
source’s release, licence and file hashes. The tables and columns each
parser returns are listed in [dvobject structures by
parser](https://docs.ropensci.org/dbparser/articles/dvobject_structures.html).

Coming from dbparser 1.x? DrugBank column names changed in 2.x (for
example, `cett$targets$general_information` has `target_id` and
`drugbank_id` where 1.x had `id` and `parent_key`); every renamed column
is listed in [Migrating from
1.x](https://docs.ropensci.org/dbparser/articles/migrating_from_1x.html).

## Use dbparser from Claude

[dbparser.mcp](https://github.com/interstellar-sci/dbparser.mcp) lets
Claude Code and Claude Desktop parse and read your local database files
through dbparser, with each dataset’s source, release and licence in
every answer. Install:

\
`remotes``::`[`install_github`](https://remotes.r-lib.org/reference/install_github.html)`(``"interstellar-sci/dbparser.mcp"``)`

## Used in published research

- Hammoud Z, et al. (2025). Multipath2.0: extending multilayer
  reproducible pathway models with omics data. *Computer Methods and
  Programs in Biomedicine Update*.
  [doi:10.1016/j.cmpbup.2025.100189](https://doi.org/10.1016/j.cmpbup.2025.100189)
- Su Y, et al. (2024). Multi-ancestry proteome-phenome-wide Mendelian
  randomization offers a comprehensive protein-disease atlas. *medRxiv*
  (preprint).
  [doi:10.1101/2024.10.17.24315553](https://doi.org/10.1101/2024.10.17.24315553)
- Rischke S, et al. (2023). Machine learning identifies right index
  finger tenderness as key signal of DAS28-CRP based psoriatic arthritis
  activity. *Scientific Reports*.
  [doi:10.1038/s41598-023-49574-4](https://doi.org/10.1038/s41598-023-49574-4)
- Namiot ED, et al. (2023). The international clinical trials registry
  platform (ICTRP): data integrity and the trends in clinical trials,
  diseases, and drugs. *Frontiers in Pharmacology*.
  [doi:10.3389/fphar.2023.1228148](https://doi.org/10.3389/fphar.2023.1228148)
- Parolo S, et al. (2023). Single-cell-led drug repurposing for
  Alzheimer’s disease. *Scientific Reports*.
  [doi:10.1038/s41598-023-27420-x](https://doi.org/10.1038/s41598-023-27420-x)
- Schubert NMA, et al. (2022). Transcriptome-guided identification of
  drugs for repurposing to treat age-related hearing loss.
  *Biomolecules*.
  [doi:10.3390/biom12040498](https://doi.org/10.3390/biom12040498)
- Mercatelli D, et al. (2022). Detection of pan-cancer surface protein
  biomarkers via a network-based approach on transcriptomics data.
  *Briefings in Bioinformatics*.
  [doi:10.1093/bib/bbac400](https://doi.org/10.1093/bib/bbac400)
- Yang C, et al. (2021). Mapping the landscape of synthetic lethal
  interactions in liver cancer. *Theranostics*.
  [doi:10.7150/thno.63416](https://doi.org/10.7150/thno.63416)
- Pérez-Moraga R, et al. (2021). A COVID-19 drug repurposing strategy
  through quantitative homological similarities using a topological data
  analysis-based framework. *Pharmaceutics*.
  [doi:10.3390/pharmaceutics13040488](https://doi.org/10.3390/pharmaceutics13040488)
- Hammoud Z, Kramer F (2020). Mulath: an R package to generate
  integrated reproducible pathway models. *Biology*.
  [doi:10.3390/biology9120483](https://doi.org/10.3390/biology9120483)

dbparser is listed in the [CRAN Epidemiology Task
View](https://CRAN.R-project.org/view=Epidemiology) and described in our
[JOSS paper](https://doi.org/10.21105/joss.09950).

## Ecosystem

| Package | Description | Links |
|----|----|----|
| [dbdataset](https://interstellar-sci.github.io/dbdataset/) | Pre-parsed DrugBank datasets ready for analysis | [GitHub](https://github.com/interstellar-sci/dbdataset) |
| [covid19dbcand](https://github.com/interstellar-sci/covid19dbcand) | COVID-19 drug candidate datasets | [GitHub](https://github.com/interstellar-sci/covid19dbcand) |
| [periscope2](https://periscopeapps.org/) | Shiny framework for interactive dashboards | [CRAN](https://cran.r-project.org/package=periscope2) |

## Citation

If you use `dbparser` in published research, please cite our JOSS paper:

``` R
Ali et al., (2026). dbparser: An R Package for Parsing and Integrating
Pharmacological Databases. Journal of Open Source Software, 11(118),
9950, https://doi.org/10.21105/joss.09950
```

\
[`citation`](https://rdrr.io/r/utils/citation.html)`(``"dbparser"``)`

If you find `dbparser` useful, consider ⭐ starring the [GitHub
repository](https://github.com/ropensci/dbparser) and sharing it with
colleagues.

## Contributing

We welcome contributions! Please review our [Contributing
Guide](https://docs.ropensci.org/dbparser/CONTRIBUTING.html).

Please note that the `dbparser` project is released with a [Contributor
Code of
Conduct](https://docs.ropensci.org/dbparser/CODE_OF_CONDUCT.html). By
contributing to this project, you agree to abide by its terms.

## Support and services

dbparser is maintained by [Interstellar](https://interstellar-sci.com).
It is and will remain open source under the MIT licence: every parser
for an open database is part of this package. Bug reports and feature
requests are welcome in the [issue
tracker](https://github.com/ropensci/dbparser/issues).

For organisations that need more, Interstellar offers:

- **dbparser Pro:** loads licensed sources (for example DrugBank, under
  your own licence) and your private data into PostgreSQL, matches
  products and ingredients across sources, with scheduled refresh,
  release-to-release comparison and validation reports.
- **Services:** custom parsing of additional or in-house data sources
  and their integration into existing pipelines and databases, analysis
  apps and training for life-science teams.

> **Try DrugVerse Scope.** A free web tool built on dbparser by the same
> team that shows drug and target information from public sources: one
> page per drug or gene, with its mechanism, where it is approved
> (Health Canada, FDA), its indications and safety signals, and the
> source and version of each fact. Free Community account:
> <https://interstellar-sci.com/signup> · Research use only.

Contact: <info@interstellar-sci.com>

|  | dbparser (free, open source) | dbparser Pro |
|----|:--:|:--:|
| Parsers: DrugBank XML (from your own download), OnSIDES, TWOSIDES, HPO, HGNC, Health Canada DPD, openFDA (<Drugs@FDA>, NDC), Open Targets, ChEMBL (more coming). Each source keeps its own licence. | ✓ | ✓ |
| dvobject format with source, release, licence and checksum metadata | ✓ | ✓ |
| Merge DrugBank with OnSIDES, TWOSIDES and HPO, and subset parsed DrugBank and OnSIDES datasets | ✓ | ✓ |
| Documentation, vignettes and examples | ✓ | ✓ |
| Community help on GitHub Discussions | ✓ | ✓ |
| Cross-source matching: products, ingredients and salt forms joined across DrugBank, Health Canada, FDA and other registers |  | ✓ |
| Licensed sources (for example DrugBank, under your own licence) and your private data loaded into PostgreSQL, with a licence gate per deployment |  | ✓ |
| Your private data joined to public sources |  | ✓ |
| Scheduled refresh when a source releases |  | ✓ |
| Release-to-release comparison |  | ✓ |
| Validation reports |  | ✓ |
| DrugVerse Scope integration |  | ✓ |
| Setup help and priority support |  | ✓ |

**Stay updated**

- Releases: on GitHub, Watch → Custom → Releases.
- Announcements and questions:
  <https://github.com/ropensci/dbparser/discussions>
- Interstellar: <https://interstellar-sci.com>

[![ropensci_footer](https://ropensci.org/public_images/github_footer.png)](https://ropensci.org)
