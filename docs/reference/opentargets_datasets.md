# Datasets parseOpenTargets() reads by default

The Open Targets Platform datasets dbparser documents and tests: drugs,
mechanisms, warnings and pharmacovigilance; clinical indications and
targets; diseases; targets and the target datasets split out of `target`
in release 26.09; GO terms.

## Usage

``` r
opentargets_datasets()
```

## Value

character vector of dataset (folder) names

## See also

Other opentargets:
[`downloadOpenTargets()`](https://docs.ropensci.org/dbparser/reference/downloadOpenTargets.md),
[`parseOpenTargets()`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md)

## Examples

``` r
opentargets_datasets()
#>  [1] "drug_molecule"            "drug_mechanism_of_action"
#>  [3] "drug_warning"             "pharmacovigilance"       
#>  [5] "clinical_indication"      "clinical_target"         
#>  [7] "disease"                  "target"                  
#>  [9] "target_tractability"      "target_safety_event"     
#> [11] "chemical_probe"           "homology"                
#> [13] "transcript"               "go"                      
```
