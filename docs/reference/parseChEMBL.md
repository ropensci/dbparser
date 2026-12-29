# Parse the ChEMBL SQLite Database

Reads selected tables of a ChEMBL release's SQLite database (molecules
and their hierarchy, synonyms and structures; mechanisms; drug warnings;
targets, their components and protein classes) and returns them as a
`dvobject`.

## Usage

``` r
parseChEMBL(
  sqlite_path,
  release = NULL,
  release_date = NULL,
  retrieved_at = NULL
)
```

## Arguments

- sqlite_path:

  Character. Path to the ChEMBL SQLite file (`chembl_NN.db`) or to the
  release's `chembl_NN_sqlite.tar.gz` (the database is extracted to a
  temporary folder and removed after).

- release:

  Character or NULL. Release label; default: from the database's
  `version` table.

- release_date:

  Date, `"YYYY-MM-DD"` or NULL. Default: from the database's `version`
  table.

- retrieved_at:

  Date, `"YYYY-MM-DD"` or NULL. Download date.

## Value

A `dvobject` with one tibble per table of
[`chembl_tables()`](https://docs.ropensci.org/dbparser/reference/chembl_tables.md),
plus `drug_warning_country`.

## Details

Tables are returned as ChEMBL has them: same table and column names,
same keys (`molregno`, `tid`, `component_id`, `protein_class_id`), no
joins and no inheritance down the molecule hierarchy. A synonym,
mechanism or warning stays on the molecule ChEMBL gives it;
`molecule_hierarchy` is the link table (`molregno`, `parent_molregno`,
`active_molregno`). Two large text columns are left out
(`compound_structures.molfile`, `component_sequences.sequence`; see
[`chembl_tables()`](https://docs.ropensci.org/dbparser/reference/chembl_tables.md)).

Withdrawals are in `drug_warning` as ChEMBL records them: `warning_type`
("Withdrawn" or "Black Box Warning"), `warning_class`, `warning_country`
and `warning_year`. `drug_warning_country` has one row per warning and
country, split from `warning_country` on ";". Nothing is read from
`warning_description`.

The release and its date are read from the database's own `version`
table when present: of its rows (one per component, e.g. EFO, RDKit),
the one named `ChEMBL_<number>` (e.g. "ChEMBL_37"); `release` and
`release_date` override them. ChEMBL data are licensed under CC BY-SA
3.0; ChEMBL asks that its IDs be kept and its release shown. Both are
recorded in the object's metadata (see
[`get_source_metadata`](https://docs.ropensci.org/dbparser/reference/get_source_metadata.md)).

Needs the DBI and RSQLite packages (Suggests). The full database is
large (ChEMBL 37: 5.4 GB compressed); reading it needs several GB of
memory. Sample data is in the dbparser.data package, installed from
<https://interstellar-sci.r-universe.dev>.

## See also

Other chembl:
[`chembl_tables()`](https://docs.ropensci.org/dbparser/reference/chembl_tables.md)

Other parsers:
[`cett_nodes_options()`](https://docs.ropensci.org/dbparser/reference/cett_nodes_options.md),
[`drug_node_options()`](https://docs.ropensci.org/dbparser/reference/drug_node_options.md),
[`parseDrugBank()`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md),
[`parseHGNC()`](https://docs.ropensci.org/dbparser/reference/parseHGNC.md),
[`parseHPO()`](https://docs.ropensci.org/dbparser/reference/parseHPO.md),
[`parseHealthCanadaDPD()`](https://docs.ropensci.org/dbparser/reference/parseHealthCanadaDPD.md),
[`parseOnSIDES()`](https://docs.ropensci.org/dbparser/reference/parseOnSIDES.md),
[`parseOpenFDA()`](https://docs.ropensci.org/dbparser/reference/parseOpenFDA.md),
[`parseOpenTargets()`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md),
[`parseTWOSIDES()`](https://docs.ropensci.org/dbparser/reference/parseTWOSIDES.md),
[`references_node_options()`](https://docs.ropensci.org/dbparser/reference/references_node_options.md)

## Examples

``` r
if (requireNamespace("dbparser.data", quietly = TRUE) &&
    requireNamespace("RSQLite", quietly = TRUE)) {
  chembl <- parseChEMBL(
    dbparser.data::dbparser_data_path("chembl", "chembl_37_sample.db"))
  chembl$molecule_hierarchy
  get_source_metadata(chembl)
}
#> Reading ChEMBL 'molecule_dictionary'...
#> Reading ChEMBL 'molecule_hierarchy'...
#> Reading ChEMBL 'molecule_synonyms'...
#> Reading ChEMBL 'compound_structures'...
#> Reading ChEMBL 'drug_mechanism'...
#> Reading ChEMBL 'drug_warning'...
#> Reading ChEMBL 'target_dictionary'...
#> Reading ChEMBL 'target_components'...
#> Reading ChEMBL 'component_sequences'...
#> Reading ChEMBL 'component_class'...
#> Reading ChEMBL 'protein_classification'...
#> # A tibble: 1 × 12
#>   metadata_version source source_name       release   release_date retrieved_at
#>   <chr>            <chr>  <chr>             <chr>     <date>       <date>      
#> 1 1                chembl ChEMBL (EMBL-EBI) ChEMBL_37 2026-05-01   NA          
#> # ℹ 6 more variables: source_url <chr>, licence <chr>, licence_url <chr>,
#> #   attribution <chr>, files <list>, parser <chr>
```
