# Parse Open Targets Platform Datasets

Reads Open Targets Platform datasets (one folder of parquet files per
dataset, as published) and returns a `dvobject` with each dataset as a
set of flat tables.

## Usage

``` r
parseOpenTargets(
  data_dir,
  datasets = NULL,
  release = NULL,
  release_date = NULL,
  retrieved_at = NULL
)
```

## Arguments

- data_dir:

  Character. Folder holding one folder per dataset.

- datasets:

  Character or NULL. Datasets to read; NULL reads every dataset of
  [`opentargets_datasets()`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md)
  found in `data_dir`.

- release:

  Character or NULL. Release, e.g. `"26.12"`.

- release_date:

  Date, `"YYYY-MM-DD"` or NULL. Release date.

- retrieved_at:

  Date, `"YYYY-MM-DD"` or NULL. Download date.

## Value

A `dvobject` with one element per dataset; each is a named list of
tibbles, the dataset's own table first (named like the dataset), then
its child tables.

## Details

Each dataset is flattened the same way:

- struct columns are unpacked into `<struct>_<field>` columns, including
  structs inside structs;

- each array column becomes a child table named `<dataset>_<column>`,
  keyed by `<dataset>_id`: the parent's `id`, else the first of
  `transcriptId`, `targetId`, `diseaseId` that is unique, else a
  `surrogate_id` row number added to the parent (so every child row
  points to exactly one parent row); the elements' own structs are
  unpacked.

Values are not changed, renamed or joined across datasets. A child table
holds only real values: a row whose columns other than `<dataset>_id`
are all empty (NA, or an empty array) is dropped, so a record with no
values for a field, such as a molecule with no trade names, has no rows
in that child table. A child table is left out when no row has a value.

The release and its date are not in the files: pass them. The Platform
data are marked CC0 1.0; some integrated sources carry their own terms
(the licence page lists them, e.g. ChEMBL under CC BY-SA 3.0). Both are
recorded in the object's metadata (see
[`get_source_metadata`](https://docs.ropensci.org/dbparser/reference/get_source_metadata.md)).

Needs the arrow and tidyr packages (both in Suggests). Sample files are
in the dbparser.data package, installed from
<https://interstellar-sci.r-universe.dev>.

## See also

Other opentargets:
[`downloadOpenTargets()`](https://docs.ropensci.org/dbparser/reference/downloadOpenTargets.md),
[`opentargets_datasets()`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md)

Other parsers:
[`cett_nodes_options()`](https://docs.ropensci.org/dbparser/reference/cett_nodes_options.md),
[`drug_node_options()`](https://docs.ropensci.org/dbparser/reference/drug_node_options.md),
[`parseChEMBL()`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md),
[`parseDrugBank()`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md),
[`parseHGNC()`](https://docs.ropensci.org/dbparser/reference/parseHGNC.md),
[`parseHPO()`](https://docs.ropensci.org/dbparser/reference/parseHPO.md),
[`parseHealthCanadaDPD()`](https://docs.ropensci.org/dbparser/reference/parseHealthCanadaDPD.md),
[`parseOnSIDES()`](https://docs.ropensci.org/dbparser/reference/parseOnSIDES.md),
[`parseOpenFDA()`](https://docs.ropensci.org/dbparser/reference/parseOpenFDA.md),
[`parseTWOSIDES()`](https://docs.ropensci.org/dbparser/reference/parseTWOSIDES.md),
[`references_node_options()`](https://docs.ropensci.org/dbparser/reference/references_node_options.md)

## Examples

``` r
if (requireNamespace("dbparser.data", quietly = TRUE) &&
    requireNamespace("arrow", quietly = TRUE) &&
    requireNamespace("tidyr", quietly = TRUE)) {
  ot <- parseOpenTargets(dbparser.data::dbparser_data_path("opentargets", "26.12"),
                         datasets     = c("drug_molecule", "drug_warning"),
                         release      = "26.12",
                         release_date = "2026-12-03")
  names(ot$drug_molecule)
  get_source_metadata(ot)
}
#> Parsing Open Targets 'drug_molecule'...
#> Parsing Open Targets 'drug_warning'...
#> # A tibble: 1 × 12
#>   metadata_version source       source_name    release release_date retrieved_at
#>   <chr>            <chr>        <chr>          <chr>   <date>       <date>      
#> 1 1                open_targets Open Targets … 26.12   2026-12-03   NA          
#> # ℹ 6 more variables: source_url <chr>, licence <chr>, licence_url <chr>,
#> #   attribution <chr>, files <list>, parser <chr>
```
