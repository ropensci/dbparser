# Package index

## Drugs Databases Parser

Parse public drug databases and converted them into dvobject

- [`cett_nodes_options()`](https://docs.ropensci.org/dbparser/reference/cett_nodes_options.md)
  : returns carriers, enzymes,targets and transporters node valid
  options.
- [`drug_node_options()`](https://docs.ropensci.org/dbparser/reference/drug_node_options.md)
  : returns drug node valid options.
- [`parseChEMBL()`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md)
  : Parse the ChEMBL SQLite Database
- [`parseDrugBank()`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md)
  : parseDrugBank
- [`parseHGNC()`](https://docs.ropensci.org/dbparser/reference/parseHGNC.md)
  : Parse the HGNC Gene Nomenclature Files
- [`parseHPO()`](https://docs.ropensci.org/dbparser/reference/parseHPO.md)
  : Parse HPO Gene-Phenotype Associations
- [`parseHealthCanadaDPD()`](https://docs.ropensci.org/dbparser/reference/parseHealthCanadaDPD.md)
  : Parse the Health Canada Drug Product Database (DPD) Data Extract
- [`parseOnSIDES()`](https://docs.ropensci.org/dbparser/reference/parseOnSIDES.md)
  : Parse the OnSIDES Core Relational Database
- [`parseOpenFDA()`](https://docs.ropensci.org/dbparser/reference/parseOpenFDA.md)
  : Parse the openFDA Drugs@FDA and NDC Directory Downloads
- [`parseOpenTargets()`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md)
  : Parse Open Targets Platform Datasets
- [`parseTWOSIDES()`](https://docs.ropensci.org/dbparser/reference/parseTWOSIDES.md)
  : Parse the TWOSIDES Drug-Drug Interaction Database
- [`references_node_options()`](https://docs.ropensci.org/dbparser/reference/references_node_options.md)
  : returns references node valid options.

## Open Targets

Read Open Targets Platform datasets, download them, and list the ones
parseOpenTargets() reads

- [`parseOpenTargets()`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md)
  : Parse Open Targets Platform Datasets
- [`downloadOpenTargets()`](https://docs.ropensci.org/dbparser/reference/downloadOpenTargets.md)
  : Download Open Targets Platform Datasets
- [`opentargets_datasets()`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md)
  : Datasets parseOpenTargets() reads by default

## ChEMBL

Read a ChEMBL SQLite database and list the tables parseChEMBL() reads

- [`parseChEMBL()`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md)
  : Parse the ChEMBL SQLite Database
- [`chembl_tables()`](https://docs.ropensci.org/dbparser/reference/chembl_tables.md)
  : Tables parseChEMBL() reads

## Utility functions

Different functions to handle dvobject

- [`add_database_info()`](https://docs.ropensci.org/dbparser/reference/add_database_info.md)
  : add_database_info Assign passed databases db metadata to passed
  dvobject
- [`get_genes_for_phenotype()`](https://docs.ropensci.org/dbparser/reference/get_genes_for_phenotype.md)
  : Get Genes Associated with a Phenotype
- [`get_source_metadata()`](https://docs.ropensci.org/dbparser/reference/get_source_metadata.md)
  : Get the source metadata of a dvobject
- [`search_phenotypes()`](https://docs.ropensci.org/dbparser/reference/search_phenotypes.md)
  : Search HPO Phenotypes by Keyword
- [`show_dvobject_metadata()`](https://docs.ropensci.org/dbparser/reference/show_dvobject_metadata.md)
  : Display dvobject Metadata
- [`subset_drugbank_dvobject()`](https://docs.ropensci.org/dbparser/reference/subset_drugbank_dvobject.md)
  : Subset a DrugBank dvobject by a vector of DrugBank IDs
- [`subset_onsides_dvobject()`](https://docs.ropensci.org/dbparser/reference/subset_onsides_dvobject.md)
  : Subset an OnSIDES dvobject by a vector of RxNorm Ingredient IDs
  (Schema-Aware)

## Merge functions

Different functions to merge different types of dvobjects

- [`merge_drugbank_hpo()`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_hpo.md)
  : Merge DrugBank and HPO Gene-Phenotype Database Objects
- [`merge_drugbank_onsides()`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_onsides.md)
  : Merge DrugBank and OnSIDES Database Objects
- [`merge_drugbank_twosides()`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_twosides.md)
  : Merge a DrugBank dvobject with a TWOSIDES dvobject
