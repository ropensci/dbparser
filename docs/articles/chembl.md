# ChEMBL: molecules, hierarchy, mechanisms and warnings

[`parseChEMBL()`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md)
reads a [ChEMBL](https://www.ebi.ac.uk/chembl/) SQLite release into a
`dvobject`: molecules and their hierarchy, synonyms and structures,
mechanisms of action, targets with their components and protein classes,
and drug warnings. ChEMBL is returned as it is: no value is copied from
a parent molecule to its salts or forms, or back.

## The sample data

dbparser ships no ChEMBL data. A small extract of ChEMBL 37 (eleven
drugs and the molecules ChEMBL links to them, about 230 KB) is in the
`dbparser.data` package, on r-universe rather than CRAN, under ChEMBL’s
own licence (CC BY-SA 3.0):

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"dbparser.data"``,`\
`                 repos ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"https://interstellar-sci.r-universe.dev"``, `[`getOption`](https://rdrr.io/r/base/options.html)`(``"repos"``)``)``)`\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"DBI"``, ``"RSQLite"``)``)`

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
`sample_db`` ``<-`` ``dbparser.data``::`[`dbparser_data_path`](https://rdrr.io/pkg/dbparser.data/man/dbparser_data_path.html)`(``"chembl"``, ``"chembl_37_sample.db"``)`\
`chembl``    ``<-`` `[`parseChEMBL`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md)`(``sample_db``, retrieved_at ``=`` ``"2026-12-28"``)`\
[`names`](https://rdrr.io/r/base/names.html)`(``chembl``)`\
`#>  [1] "molecule_dictionary"    "molecule_hierarchy"     "molecule_synonyms"     `\
`#>  [4] "compound_structures"    "drug_mechanism"         "drug_warning"          `\
`#>  [7] "target_dictionary"      "target_components"      "component_sequences"   `\
`#> [10] "component_class"        "protein_classification" "drug_warning_country"`

For a full release, download `chembl_<n>_sqlite.tar.gz` from ChEMBL’s
[releases
folder](https://ftp.ebi.ac.uk/pub/databases/chembl/ChEMBLdb/releases/)
and pass the extracted `.db` file, or the tarball itself. The chembl_37
database is about 30 GB once extracted; parsing it took about three
minutes and 2.6 GB of memory on a laptop.

\
`chembl`` ``<-`` `[`parseChEMBL`](https://docs.ropensci.org/dbparser/reference/parseChEMBL.md)`(``"chembl_37/chembl_37_sqlite/chembl_37.db"``)`

## Molecules and their hierarchy

ChEMBL links each salt or form to its parent in `molecule_hierarchy`, by
`molregno`. A small helper turns `molregno` into ChEMBL IDs:

\
`molecules`` ``<-`` ``chembl``$``molecule_dictionary`\
`id_of`` ``<-`` ``function``(``molregno``)`` ``molecules``$``chembl_id``[`[`match`](https://rdrr.io/r/base/match.html)`(``molregno``, ``molecules``$``molregno``)``]`\
\
`hierarchy`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  molecule ``=`` ``id_of``(``chembl``$``molecule_hierarchy``$``molregno``)``,`\
`  name     ``=`` ``molecules``$``pref_name``[`[`match`](https://rdrr.io/r/base/match.html)`(``chembl``$``molecule_hierarchy``$``molregno``, ``molecules``$``molregno``)``]``,`\
`  parent   ``=`` ``id_of``(``chembl``$``molecule_hierarchy``$``parent_molregno``)``,`\
`  active   ``=`` ``id_of``(``chembl``$``molecule_hierarchy``$``active_molregno``)``)`\
`hierarchy``[``hierarchy``$``molecule`` ``!=`` ``hierarchy``$``parent`` ``|`` ``hierarchy``$``molecule`` ``!=`` ``hierarchy``$``active``, ``]`\
`#>         molecule                          name        parent        active`\
`#> 5   CHEMBL271227           ABIRATERONE ACETATE  CHEMBL271227  CHEMBL254328`\
`#> 6  CHEMBL1200563           CERIVASTATIN SODIUM    CHEMBL1477    CHEMBL1477`\
`#> 8  CHEMBL1697753             ASPIRIN DL-LYSINE      CHEMBL25      CHEMBL25`\
`#> 10 CHEMBL2296002                          <NA>      CHEMBL25      CHEMBL25`\
`#> 11 CHEMBL3137326              DEUTETRABENAZINE  CHEMBL117785  CHEMBL117785`\
`#> 13 CHEMBL3833342             NUSINERSEN SODIUM CHEMBL3301572 CHEMBL3301572`\
`#> 14 CHEMBL4297545 LUTETIUM OXODOTREOTIDE LU-177 CHEMBL4302409 CHEMBL4302409`

Abiraterone acetate is its own parent in chembl_37, with abiraterone as
its active form. The parser keeps that as ChEMBL records it.

## Trade names stay where ChEMBL puts them

Deutetrabenazine’s parent is tetrabenazine, but the trade names are on
each molecule’s own `molregno`:

\
`synonyms`` ``<-`` ``chembl``$``molecule_synonyms`\
`trade``    ``<-`` ``synonyms``[``synonyms``$``syn_type`` ``==`` ``"TRADE_NAME"``, ``]`\
`trade``$``molecule`` ``<-`` ``id_of``(``trade``$``molregno``)`\
`trade``[``trade``$``molecule`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"CHEMBL117785"``, ``"CHEMBL3137326"``)``, `[`c`](https://rdrr.io/r/base/c.html)`(``"molecule"``, ``"synonyms"``)``]`\
`#> ``# A tibble: 8 × 2`\
`#>   molecule      synonyms     `\
`#>   ``<chr>``         ``<chr>``        `\
`#> ``1`` CHEMBL117785  Nitoman      `\
`#> ``2`` CHEMBL117785  Revocon      `\
`#> ``3`` CHEMBL117785  Tetmodis     `\
`#> ``4`` CHEMBL117785  Tetrabenazine`\
`#> ``5`` CHEMBL117785  Xenazine     `\
`#> ``6`` CHEMBL117785  Xenazine 25  `\
`#> ``7`` CHEMBL3137326 Austedo      `\
`#> ``8`` CHEMBL3137326 Austedo xr`

## Withdrawals

Withdrawals come from ChEMBL’s structured `drug_warning` columns, never
from the free-text description. `drug_warning_country` has one row per
warning and country:

\
`countries`` ``<-`` ``chembl``$``drug_warning_country`\
`withdrawn`` ``<-`` ``countries``[``countries``$``warning_type`` ``==`` ``"Withdrawn"``, ``]`\
`withdrawn``$``molecule`` ``<-`` ``id_of``(``withdrawn``$``molregno``)`\
[`unique`](https://rdrr.io/r/base/unique.html)`(``withdrawn``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"molecule"``, ``"country"``, ``"warning_year"``)``]``)`\
`#> ``# A tibble: 2 × 3`\
`#>   molecule      country   warning_year`\
`#>   ``<chr>``         ``<chr>``            ``<int>`\
`#> ``1`` CHEMBL1200563 Worldwide         ``2``001`\
`#> ``2`` CHEMBL1477    Worldwide         ``2``001`

## Mechanisms, targets and protein classes

\
`mechanisms`` ``<-`` ``chembl``$``drug_mechanism`\
`mechanisms``$``molecule`` ``<-`` ``id_of``(``mechanisms``$``molregno``)`\
`mechanisms``$``target``   ``<-`` ``chembl``$``target_dictionary``$``pref_name``[`\
`  `[`match`](https://rdrr.io/r/base/match.html)`(``mechanisms``$``tid``, ``chembl``$``target_dictionary``$``tid``)``]`\
`mechanisms``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"molecule"``, ``"mechanism_of_action"``, ``"action_type"``, ``"target"``)``]`\
`#> ``# A tibble: 15 × 4`\
`#>    molecule      mechanism_of_action                          action_type target`\
`#>    ``<chr>``         ``<chr>``                                        ``<chr>``       ``<chr>`` `\
`#> `` 1`` CHEMBL1201585 Receptor protein-tyrosine kinase erbB-2 inh… INHIBITOR   Recep…`\
`#> `` 2`` CHEMBL1743082 Receptor protein-tyrosine kinase erbB-2 bin… BINDING AG… Recep…`\
`#> `` 3`` CHEMBL271227  Cytochrome P450 17A1 inhibitor               INHIBITOR   Stero…`\
`#> `` 4`` CHEMBL1200563 HMG-CoA reductase inhibitor                  INHIBITOR   3-hyd…`\
`#> `` 5`` CHEMBL1743082 Tubulin inhibitor                            INHIBITOR   Tubul…`\
`#> `` 6`` CHEMBL25      Cyclooxygenase inhibitor                     INHIBITOR   Cyclo…`\
`#> `` 7`` CHEMBL117785  Synaptic vesicular amine transporter inhibi… INHIBITOR   Synap…`\
`#> `` 8`` CHEMBL3833342 SMN2 pre-mRNA positive modulator             POSITIVE M… SMN2 …`\
`#> `` 9`` CHEMBL1743082 Receptor protein-tyrosine kinase erbB-2 bin… BINDING AG… Recep…`\
`#> ``10`` CHEMBL254328  Cytochrome P450 17A1 inhibitor               INHIBITOR   Stero…`\
`#> ``11`` CHEMBL254328  Androgen Receptor antagonist                 ANTAGONIST  Andro…`\
`#> ``12`` CHEMBL254328  Steroid 5-alpha-reductase inhibitor          INHIBITOR   Stero…`\
`#> ``13`` CHEMBL3137326 Synaptic vesicular amine transporter inhibi… INHIBITOR   Synap…`\
`#> ``14`` CHEMBL4297545 Somatostatin receptor binding agent          BINDING AG… Somat…`\
`#> ``15`` CHEMBL3833342 SMN2 pre-mRNA positive modulator             POSITIVE M… SMN2 …`

A target’s components carry protein classes, which form a tree. The
class path of HER2 (UniProt P04626), trastuzumab’s target:

\
`classes``   ``<-`` ``chembl``$``protein_classification`\
`component`` ``<-`` ``chembl``$``component_sequences``$``component_id``[``chembl``$``component_sequences``$``accession`` ``==`` ``"P04626"``]`\
`id``   ``<-`` ``chembl``$``component_class``$``protein_class_id``[``chembl``$``component_class``$``component_id`` ``==`` ``component``]`\
`path`` ``<-`` `[`character`](https://rdrr.io/r/base/character.html)`(``)`\
`while`` ``(`[`length`](https://rdrr.io/r/base/length.html)`(``id``)`` ``==`` ``1L`` ``&&`` ``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``id``)``)`` ``{`\
`  ``path`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``classes``$``pref_name``[``classes``$``protein_class_id`` ``==`` ``id``]``, ``path``)`\
`  ``id``   ``<-`` ``classes``$``parent_id``[``classes``$``protein_class_id`` ``==`` ``id``]`\
`}`\
`path`\
`#> [1] "Protein class"                       "Enzyme"                             `\
`#> [3] "Kinase"                              "Protein Kinase"                     `\
`#> [5] "TK protein kinase group"             "Tyrosine protein kinase EGFR family"`

## Release, licence and attribution

The release and its date are read from the database’s `version` table.
ChEMBL asks that its IDs are kept and its release shown; the metadata
carries the attribution sentence ChEMBL gives:

\
`meta`` ``<-`` `[`get_source_metadata`](https://docs.ropensci.org/dbparser/reference/get_source_metadata.md)`(``chembl``)`\
`meta``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"source"``, ``"release"``, ``"release_date"``, ``"licence"``)``]`\
`#> ``# A tibble: 1 × 4`\
`#>   source release   release_date licence     `\
`#>   ``<chr>``  ``<chr>``     ``<date>``       ``<chr>``       `\
`#> ``1`` chembl ChEMBL_37 2026-05-01   CC-BY-SA-3.0`\
`meta``$``attribution`\
`#> [1] "ChEMBL data is from http://www.ebi.ac.uk/chembl - the version of ChEMBL is chembl_37."`
