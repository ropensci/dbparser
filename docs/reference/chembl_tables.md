# Tables parseChEMBL() reads

The ChEMBL tables dbparser reads, with the columns it leaves out (large
text no parser output needs).

## Usage

``` r
chembl_tables()
```

## Value

named list: table name -\> columns left out (character, possibly empty)

## See also

Other chembl:
[`parseChEMBL()`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md)

## Examples

``` r
names(chembl_tables())
#>  [1] "molecule_dictionary"    "molecule_hierarchy"     "molecule_synonyms"     
#>  [4] "compound_structures"    "drug_mechanism"         "drug_warning"          
#>  [7] "target_dictionary"      "target_components"      "component_sequences"   
#> [10] "component_class"        "protein_classification"
```
