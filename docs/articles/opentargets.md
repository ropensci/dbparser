# Open Targets: drugs, mechanisms, targets and warnings

[`parseOpenTargets()`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md)
reads the [Open Targets Platform](https://platform.opentargets.org/)
datasets, which come as folders of parquet files, into a `dvobject`.
Each dataset becomes one table. Fields that hold a list of values (a
drug’s trade names, a target’s synonyms) become their own tables, linked
back to the record they belong to. Records with no values for a field
add no rows. No value is changed, renamed or joined across datasets.

## The sample data

dbparser ships no Open Targets data. A small extract of release 26.12
(15 drugs and what they link to, about 570 KB) is in the `dbparser.data`
package, on r-universe rather than CRAN. Reading parquet needs the
`arrow` package, and flattening needs `tidyr`:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"dbparser.data"``,`\
`                 repos ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"https://interstellar-sci.r-universe.dev"``, `[`getOption`](https://rdrr.io/r/base/options.html)`(``"repos"``)``)``)`\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"arrow"``, ``"tidyr"``)``)`

[`opentargets_datasets()`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md)
lists the datasets the parser reads. Here we read five of them:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
[`opentargets_datasets`](https://docs.ropensci.org/dbparser/reference/opentargets_datasets.md)`(``)`\
`#>  [1] "drug_molecule"            "drug_mechanism_of_action"`\
`#>  [3] "drug_warning"             "pharmacovigilance"       `\
`#>  [5] "clinical_indication"      "clinical_target"         `\
`#>  [7] "disease"                  "target"                  `\
`#>  [9] "target_tractability"      "target_safety_event"     `\
`#> [11] "chemical_probe"           "homology"                `\
`#> [13] "transcript"               "go"`\
\
`sample_dir`` ``<-`` ``dbparser.data``::`[`dbparser_data_path`](https://rdrr.io/pkg/dbparser.data/man/dbparser_data_path.html)`(``"opentargets"``, ``"26.12"``)`\
`ot`` ``<-`` `[`parseOpenTargets`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md)`(`\
`  ``sample_dir``,`\
`  datasets     ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"drug_molecule"``, ``"drug_mechanism_of_action"``, ``"drug_warning"``,`\
`                   ``"target"``, ``"target_safety_event"``)``,`\
`  release      ``=`` ``"26.12"``,`\
`  release_date ``=`` ``"2026-12-03"``)`\
[`names`](https://rdrr.io/r/base/names.html)`(``ot``)`\
`#> [1] "drug_molecule"            "drug_mechanism_of_action"`\
`#> [3] "drug_warning"             "target"                  `\
`#> [5] "target_safety_event"`\
[`names`](https://rdrr.io/r/base/names.html)`(``ot``$``drug_molecule``)`\
`#> [1] "drug_molecule"                 "drug_molecule_synonyms"       `\
`#> [3] "drug_molecule_tradeNames"      "drug_molecule_crossReferences"`\
`#> [5] "drug_molecule_childChemblIds"`

## Full releases

[`downloadOpenTargets()`](https://docs.ropensci.org/dbparser/reference/downloadOpenTargets.md)
copies datasets from the Platform’s public bucket into a local folder.
The full 26.12 release of the 14 datasets is about 100 MB on disk;
parsing all of it took about five minutes and 8 GB of memory on a
laptop, so read only the datasets you need.

\
[`downloadOpenTargets`](https://docs.ropensci.org/dbparser/reference/downloadOpenTargets.md)`(``"ot_26.12"``, release ``=`` ``"26.12"``,`\
`                    datasets ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"drug_molecule"``, ``"drug_mechanism_of_action"``)``)`\
`ot`` ``<-`` `[`parseOpenTargets`](https://docs.ropensci.org/dbparser/reference/parseOpenTargets.md)`(``"ot_26.12"``, release ``=`` ``"26.12"``)`

## Drugs and their trade names

\
`drugs`` ``<-`` ``ot``$``drug_molecule``$``drug_molecule`\
`drugs``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"id"``, ``"name"``, ``"drugType"``, ``"parentId"``, ``"maximumClinicalStage"``)``]`\
`#> ``# A tibble: 13 × 5`\
`#>    id            name                     drugType parentId maximumClinicalStage`\
`#>    ``<chr>``         ``<chr>``                    ``<chr>``    ``<chr>``    ``<chr>``               `\
`#> `` 1`` CHEMBL117785  TETRABENAZINE            Small m… ``NA``       APPROVAL            `\
`#> `` 2`` CHEMBL1200563 CERIVASTATIN SODIUM      Small m… CHEMBL1… APPROVAL            `\
`#> `` 3`` CHEMBL1201585 TRASTUZUMAB              Antibody ``NA``       APPROVAL            `\
`#> `` 4`` CHEMBL1477    CERIVASTATIN             Small m… ``NA``       APPROVAL            `\
`#> `` 5`` CHEMBL1743082 TRASTUZUMAB EMTANSINE    Antibod… ``NA``       APPROVAL            `\
`#> `` 6`` CHEMBL25      ASPIRIN                  Small m… ``NA``       APPROVAL            `\
`#> `` 7`` CHEMBL254328  ABIRATERONE              Small m… ``NA``       APPROVAL            `\
`#> `` 8`` CHEMBL271227  ABIRATERONE ACETATE      Small m… ``NA``       APPROVAL            `\
`#> `` 9`` CHEMBL3137326 DEUTETRABENAZINE         Small m… CHEMBL1… APPROVAL            `\
`#> ``10`` CHEMBL3301572 NUSINERSEN               Oligonu… ``NA``       APPROVAL            `\
`#> ``11`` CHEMBL3833342 NUSINERSEN SODIUM        Oligonu… CHEMBL3… APPROVAL            `\
`#> ``12`` CHEMBL4297545 LUTETIUM OXODOTREOTIDE … Protein  CHEMBL4… APPROVAL            `\
`#> ``13`` CHEMBL4302409 LUTETIUM OXODOTREOTIDE   Protein  ``NA``       APPROVAL`

Trade names are a child table, keyed by `drug_molecule_id`:

\
`trade`` ``<-`` ``ot``$``drug_molecule``$``drug_molecule_tradeNames`\
`trade``[``trade``$``drug_molecule_id`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"CHEMBL117785"``, ``"CHEMBL3137326"``)``, ``]`\
`#> ``# A tibble: 8 × 3`\
`#>   drug_molecule_id label         source`\
`#>   ``<chr>``            ``<chr>``         ``<chr>`` `\
`#> ``1`` CHEMBL117785     Nitoman       ChEMBL`\
`#> ``2`` CHEMBL117785     Revocon       ChEMBL`\
`#> ``3`` CHEMBL117785     Tetmodis      ChEMBL`\
`#> ``4`` CHEMBL117785     Tetrabenazine ChEMBL`\
`#> ``5`` CHEMBL117785     Xenazine      ChEMBL`\
`#> ``6`` CHEMBL117785     Xenazine 25   ChEMBL`\
`#> ``7`` CHEMBL3137326    Austedo       ChEMBL`\
`#> ``8`` CHEMBL3137326    Austedo xr    ChEMBL`

Nusinersen (CHEMBL3301572) has no trade names in this release, so it has
no rows in that table:

\
`"CHEMBL3301572"`` `[`%in%`](https://rdrr.io/r/base/match.html)` ``trade``$``drug_molecule_id`\
`#> [1] FALSE`

## Mechanisms and their targets

A mechanism has no unique ID of its own in the source, so the parser
numbers the rows (`surrogate_id`) and its child tables point to that
number:

\
`mechanisms`` ``<-`` ``ot``$``drug_mechanism_of_action``$``drug_mechanism_of_action`\
`targets``    ``<-`` ``ot``$``drug_mechanism_of_action``$``drug_mechanism_of_action_targets`\
`genes``      ``<-`` ``ot``$``target``$``target`\
\
`acts_on`` ``<-`` `[`merge`](https://rdrr.io/r/base/merge.html)`(``mechanisms``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"surrogate_id"``, ``"mechanismOfAction"``, ``"actionType"``)``]``,`\
`                 ``targets``, by.x ``=`` ``"surrogate_id"``, by.y ``=`` ``"drug_mechanism_of_action_id"``)`\
`acts_on``$``symbol`` ``<-`` ``genes``$``approvedSymbol``[`[`match`](https://rdrr.io/r/base/match.html)`(``acts_on``$``targets``, ``genes``$``id``)``]`\
[`head`](https://rdrr.io/r/utils/head.html)`(``acts_on``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"mechanismOfAction"``, ``"actionType"``, ``"symbol"``)``]``, ``8``)`\
`#>                                       mechanismOfAction    actionType  symbol`\
`#> 1                          Androgen Receptor antagonist    ANTAGONIST      AR`\
`#> 2                              Cyclooxygenase inhibitor     INHIBITOR   PTGS2`\
`#> 3                              Cyclooxygenase inhibitor     INHIBITOR   PTGS1`\
`#> 4                        Cytochrome P450 17A1 inhibitor     INHIBITOR CYP17A1`\
`#> 5                        Cytochrome P450 17A1 inhibitor     INHIBITOR CYP17A1`\
`#> 6                           HMG-CoA reductase inhibitor     INHIBITOR   HMGCR`\
`#> 7 Receptor protein-tyrosine kinase erbB-2 binding agent BINDING AGENT   ERBB2`\
`#> 8     Receptor protein-tyrosine kinase erbB-2 inhibitor     INHIBITOR   ERBB2`

## Drug warnings

Withdrawals and boxed warnings come with their country and year as
separate columns:

\
`warnings`` ``<-`` ``ot``$``drug_warning``$``drug_warning`\
`warnings``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"warningType"``, ``"toxicityClass"``, ``"country"``, ``"year"``)``]`\
`#> ``# A tibble: 18 × 4`\
`#>    warningType       toxicityClass            country        year`\
`#>    ``<chr>``             ``<chr>``                    ``<chr>``         ``<int>`\
`#> `` 1`` Black Box Warning psychiatric toxicity     United States    ``NA`\
`#> `` 2`` Black Box Warning psychiatric toxicity     United States    ``NA`\
`#> `` 3`` Black Box Warning teratogenicity           United States    ``NA`\
`#> `` 4`` Black Box Warning respiratory toxicity     United States    ``NA`\
`#> `` 5`` Black Box Warning cardiotoxicity           United States    ``NA`\
`#> `` 6`` Black Box Warning hepatotoxicity           United States    ``NA`\
`#> `` 7`` Black Box Warning cardiotoxicity           United States    ``NA`\
`#> `` 8`` Black Box Warning teratogenicity           United States    ``NA`\
`#> `` 9`` Withdrawn         musculoskeletal toxicity Worldwide      ``2``001`\
`#> ``10`` Withdrawn         musculoskeletal toxicity Worldwide      ``2``001`\
`#> ``11`` Withdrawn         ``NA``                       Worldwide      ``2``001`\
`#> ``12`` Withdrawn         ``NA``                       Worldwide      ``2``001`\
`#> ``13`` Withdrawn         nephrotoxicity           Worldwide      ``2``001`\
`#> ``14`` Withdrawn         musculoskeletal toxicity Worldwide      ``2``001`\
`#> ``15`` Withdrawn         nephrotoxicity           Worldwide      ``2``001`\
`#> ``16`` Black Box Warning dermatological toxicity  United States    ``NA`\
`#> ``17`` Black Box Warning infectious disease       United States    ``NA`\
`#> ``18`` Black Box Warning hepatotoxicity           United States    ``NA`

## Target safety events

\
`events`` ``<-`` ``ot``$``target_safety_event``$``target_safety_event`\
[`head`](https://rdrr.io/r/utils/head.html)`(``events``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"targetId"``, ``"event"``, ``"datasource"``)``]``)`\
`#> ``# A tibble: 6 × 3`\
`#>   targetId        event                            datasource`\
`#>   ``<chr>``           ``<chr>``                            ``<chr>``     `\
`#> ``1`` ENSG00000073756 Decrease, Population growth rate AOP-Wiki  `\
`#> ``2`` ENSG00000073756 Decrease, Population growth rate AOP-Wiki  `\
`#> ``3`` ENSG00000073756 Decrease, Population growth rate AOP-Wiki  `\
`#> ``4`` ENSG00000073756 Decrease, Population growth rate AOP-Wiki  `\
`#> ``5`` ENSG00000073756 Decrease, Population growth rate AOP-Wiki  `\
`#> ``6`` ENSG00000073756 N/A, Reproductive failure        AOP-Wiki`

## Release, licence and attribution

The release and its date are not in the files, so they are passed to the
parser. The Platform data are marked CC0 1.0; the drug datasets come
from ChEMBL, which is licensed CC BY-SA 3.0 (see the [Open Targets
licence page](https://platform-docs.opentargets.org/licence)).

\
`meta`` ``<-`` `[`get_source_metadata`](https://docs.ropensci.org/dbparser/reference/get_source_metadata.md)`(``ot``)`\
`meta``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"source"``, ``"release"``, ``"release_date"``, ``"licence"``)``]`\
`#> ``# A tibble: 1 × 4`\
`#>   source       release release_date licence`\
`#>   ``<chr>``        ``<chr>``   ``<date>``       ``<chr>``  `\
`#> ``1`` open_targets 26.12   2026-12-03   CC0-1.0`\
[`cat`](https://rdrr.io/r/base/cat.html)`(`[`strwrap`](https://rdrr.io/r/base/strwrap.html)`(``meta``$``attribution``)``, sep ``=`` ``"\n"``)`\
`#> Buniello, A. et al. (2025). Open Targets Platform: facilitating`\
`#> therapeutic hypotheses building in drug discovery. Nucleic Acids`\
`#> Research. https://academic.oup.com/nar/article/53/D1/D1467/7917960`
