# Download Open Targets Platform Datasets

Copies dataset folders of an Open Targets Platform release from the
Platform's public AWS bucket (`open-targets-public-data-releases`,
`eu-west-1`, anonymous access) into `dest_dir/<dataset>/`. Existing
files are overwritten. Needs the arrow package built with S3 support.

## Usage

``` r
downloadOpenTargets(dest_dir, release, datasets = opentargets_datasets())
```

## Arguments

- dest_dir:

  Character. Folder to download into; created if missing.

- release:

  Character. Release, e.g. `"26.12"`.

- datasets:

  Character. Dataset folder names; default
  [`opentargets_datasets()`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md).

## Value

`dest_dir`, invisibly. Stops at the first dataset that fails.

## See also

Other opentargets:
[`opentargets_datasets()`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md),
[`parseOpenTargets()`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md)

## Examples

``` r
if (FALSE) { # \dontrun{
downloadOpenTargets("ot_data/26.12", release = "26.12")
} # }
```
