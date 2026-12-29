# Anticipating On-Target Drug Effects with HPO Gene-Phenotype Data

## Introduction

People who carry rare loss-of-function variants in a gene are a natural
experiment: they show what happens when the protein that gene encodes
stops working for a lifetime. When that protein is also a drug target,
their phenotypes are a preview of what the drug might do. Drug discovery
teams use this idea to support targets and to anticipate on-target
adverse effects before clinical data exist.

The [Human Phenotype Ontology](https://hpo.jax.org/) (HPO) annotates
genes with the clinical features of the Mendelian diseases they cause.
`dbparser` reads the HPO gene-phenotype associations distributed by
[Harmonizome](https://maayanlab.cloud/Harmonizome/dataset/HPO+Gene-Disease+Associations)
with
[`parseHPO()`](https://docs.ropensci.org/dbparser/reference/parseHPO.md).
It then links them to DrugBank targets by gene symbol with
[`merge_drugbank_hpo()`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_hpo.md).

This vignette asks one question for three drugs:

> Do the Mendelian phenotypes of a drug’s target genes agree with what
> we already know about the drug’s therapeutic and adverse effects?

The three drugs act through different mechanisms:

| Drug | Main target | Use |
|----|----|----|
| Bivalirudin | Thrombin (*F2*) | Anticoagulant during coronary interventions |
| Leuprolide | GnRH receptor (*GNRHR*) | Androgen deprivation, endometriosis |
| Calcitriol | Vitamin D receptor (*VDR*) | Hypocalcaemia, renal bone disease |

## Prerequisites

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`canvasXpress`](https://github.com/neuhausi/canvasXpress)`)`

## 1. Load the data

### 1.1 HPO gene-phenotype associations

The package ships a subset of the Harmonizome HPO file with every
association for seven genes. To analyse all genes, download
`gene_attribute_edges.txt.gz` from Harmonizome and pass its path to
[`parseHPO()`](https://docs.ropensci.org/dbparser/reference/parseHPO.md);
gzip-compressed files are read directly.

\
`hpo_db`` ``<-`` `[`parseHPO`](https://docs.ropensci.org/dbparser/reference/parseHPO.md)`(`\
`  `[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"extdata"``, ``"hpo_gene_attribute_edges.txt"``, package ``=`` ``"dbparser"``)``,`\
`  db_version ``=`` ``"Harmonizome 2015"``)`\
\
`hpo_db``$``genes`\
`#> ``# A tibble: 7 × 3`\
`#>   gene_symbol entrez_id n_phenotypes`\
`#>   ``<chr>``       ``<chr>``            ``<int>`\
`#> ``1`` F2          2147                71`\
`#> ``2`` GNRH1       2796                24`\
`#> ``3`` GNRHR       2798                30`\
`#> ``4`` KCNQ2       3785                69`\
`#> ``5`` MPO         4353                 7`\
`#> ``6`` SCN1A       6323               101`\
`#> ``7`` VDR         7421               183`

[`search_phenotypes()`](https://docs.ropensci.org/dbparser/reference/search_phenotypes.md)
and
[`get_genes_for_phenotype()`](https://docs.ropensci.org/dbparser/reference/get_genes_for_phenotype.md)
help explore the phenotypes:

\
[`search_phenotypes`](https://docs.ropensci.org/dbparser/reference/search_phenotypes.md)`(``hpo_db``, ``"bleeding"``)`\
`#> ``# A tibble: 3 × 4`\
`#>   hpo_id     phenotype_name          n_genes genes`\
`#>   ``<chr>``      ``<chr>``                     ``<int>`` ``<chr>`\
`#> ``1`` HP:0000225 gingival bleeding             1 F2   `\
`#> ``2`` HP:0001892 abnormal bleeding             1 F2   `\
`#> ``3`` HP:0003010 prolonged bleeding time       1 F2`\
[`get_genes_for_phenotype`](https://docs.ropensci.org/dbparser/reference/get_genes_for_phenotype.md)`(``hpo_db``, ``"hypogonadotrophic hypogonadism"``, exact ``=`` ``TRUE``)`\
`#> ``# A tibble: 2 × 5`\
`#>   gene_symbol entrez_id hpo_id     phenotype_name             association_weight`\
`#>   ``<chr>``       ``<chr>``     ``<chr>``      ``<chr>``                                   ``<dbl>`\
`#> ``1`` GNRH1       2796      HP:0000044 hypogonadotrophic hypogon…                  1`\
`#> ``2`` GNRHR       2798      HP:0000044 hypogonadotrophic hypogon…                  1`

### 1.2 DrugBank targets

Leuprolide and calcitriol come from a saved DrugBank sample. Bivalirudin
is parsed from a DrugBank XML record.

\
`two_drugs`` ``<-`` `[`readRDS`](https://rdrr.io/r/base/readRDS.html)`(`[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"two_drugs.RDS"``, package ``=`` ``"dbparser"``)``)`\
\
`bivalirudin`` ``<-`` `[`parseDrugBank`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md)`(`\
`  db_path            ``=`` `[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"extdata"``,`\
`                                   ``"drugbank_record_small_molecule.xml"``,`\
`                                   package ``=`` ``"dbparser"``)``,`\
`  drug_options       ``=`` ``NULL``,`\
`  parse_salts        ``=`` ``FALSE``,`\
`  parse_products     ``=`` ``FALSE``,`\
`  references_options ``=`` ``NULL``,`\
`  cett_options       ``=`` ``"targets"``)`

## 2. Link drug targets to phenotypes

[`merge_drugbank_hpo()`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_hpo.md)
maps each DrugBank target to its gene and adds `drugbank_id` and
`drug_name` to the HPO associations. We merge each DrugBank object and
stack the results.

\
`merged`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(`[`list`](https://rdrr.io/r/base/list.html)`(``two_drugs``, ``bivalirudin``)``, ``merge_drugbank_hpo``,`\
`                 hpo_db ``=`` ``hpo_db``)`\
\
`# drug -> target -> gene bridge, including targets without HPO data`\
`gene_bridge`` ``<-`` `[`bind_rows`](https://dplyr.tidyverse.org/reference/bind_rows.html)`(`[`lapply`](https://rdrr.io/r/base/lapply.html)`(``merged``, ``function``(``m``)`` ``{`\
`  ``m``$``integrated_data``$``DrugBank_GeneSymbol_Mapping`\
`}``)``)`\
\
`# HPO associations of the drug target genes`\
`target_phenotypes`` ``<-`` `[`bind_rows`](https://dplyr.tidyverse.org/reference/bind_rows.html)`(`[`lapply`](https://rdrr.io/r/base/lapply.html)`(``merged``, ``function``(``m``)`` ``{`\
`  ``m``$``integrated_data``$``gene_phenotype_enriched`\
`}``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``drugbank_id``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`distinct`](https://dplyr.tidyverse.org/reference/distinct.html)`(``drug_name``, ``gene_symbol``, ``hpo_id``, ``phenotype_name``)`\
\
`gene_bridge`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`select`](https://dplyr.tidyverse.org/reference/select.html)`(``drug_name``, ``target_id``, ``polypeptide_name``, ``gene_name``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`left_join`](https://dplyr.tidyverse.org/reference/mutate-joins.html)`(`[`count`](https://dplyr.tidyverse.org/reference/count.html)`(``target_phenotypes``, ``gene_symbol``, name ``=`` ``"hpo_terms"``)``,`\
`            by ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"gene_name"`` ``=`` ``"gene_symbol"``)``)`\
`#> ``# A tibble: 5 × 5`\
`#>   drug_name   target_id polypeptide_name                     gene_name hpo_terms`\
`#>   ``<chr>``       ``<chr>``     ``<chr>``                                ``<chr>``         ``<int>`\
`#> ``1`` Leuprolide  BE0000203 Gonadotropin-releasing hormone rece… GNRHR            30`\
`#> ``2`` Leuprolide  BE0010526 Progonadoliberin-1                   GNRH1            24`\
`#> ``3`` Calcitriol  BE0000779 Vitamin D3 receptor                  VDR             183`\
`#> ``4`` Calcitriol  BE0008987 Homeobox protein Hox-A10             HOXA10           ``NA`\
`#> ``5`` Bivalirudin BE0000048 Prothrombin                          F2               71`

Four of the five targets have HPO annotations. *HOXA10*, a target that
DrugBank lists for calcitriol with an unknown role
(`known_action = "unknown"`), has none. Missing phenotypes are a
coverage gap, not evidence that the target is safe to modulate.

*GNRH1* encodes the GnRH precursor, the natural ligand of the GnRH
receptor. Leuprolide is a GnRH analogue, so *GNRH1* and *GNRHR* describe
the same signalling axis.

## 3. Keep the informative phenotypes

Harmonizome propagates every annotation up the ontology. A gene
annotated with *epistaxis* is also annotated with *abnormality of the
nose*, *phenotypic abnormality* and the root term *all*. These grouping
terms, the inheritance and onset terms, and the clinical modifiers say
nothing about the gene, so we drop them.

\
`is_uninformative`` ``<-`` ``function``(``hpo_id``, ``phenotype_name``)`` ``{`\
`  ``hpo_id`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"HP:0000001"``, ``"HP:0000118"``)`` ``|`\
`    `[`grepl`](https://rdrr.io/r/base/grep.html)`(``"inheritance|onset|clinical modifier|variability|expressivity"``,`\
`          ``phenotype_name``)`` ``|`\
`    `[`grepl`](https://rdrr.io/r/base/grep.html)`(``"^(functional )?abnormal(ity)? "``, ``phenotype_name``)`` ``|`\
`    `[`grepl`](https://rdrr.io/r/base/grep.html)`(``" abnormality$|anomaly"``, ``phenotype_name``)`\
`}`\
\
`specific_phenotypes`` ``<-`` ``target_phenotypes`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``!``is_uninformative``(``hpo_id``, ``phenotype_name``)``)`\
\
[`count`](https://dplyr.tidyverse.org/reference/count.html)`(``target_phenotypes``, ``drug_name``, ``gene_symbol``, name ``=`` ``"all_terms"``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`left_join`](https://dplyr.tidyverse.org/reference/mutate-joins.html)`(`[`count`](https://dplyr.tidyverse.org/reference/count.html)`(``specific_phenotypes``, ``drug_name``, ``gene_symbol``,`\
`                  name ``=`` ``"specific_terms"``)``,`\
`            by ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"drug_name"``, ``"gene_symbol"``)``)`\
`#> ``# A tibble: 4 × 4`\
`#>   drug_name   gene_symbol all_terms specific_terms`\
`#>   ``<chr>``       ``<chr>``           ``<int>``          ``<int>`\
`#> ``1`` Bivalirudin F2                 71             21`\
`#> ``2`` Calcitriol  VDR               183             70`\
`#> ``3`` Leuprolide  GNRH1              24              6`\
`#> ``4`` Leuprolide  GNRHR              30             11`

This name-based filter is a quick heuristic. For a full analysis, filter
on the ontology structure instead, e.g. by keeping only the most
specific terms with the `ontologyIndex` package and the HPO `.obo` file.

## 4. Group phenotypes into clinical domains

To compare targets, we assign each phenotype to a clinical domain with
keyword rules. The rules are applied in order, and the first match wins.

\
`domain_rules`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`  ``"Bleeding & coagulation"``   ``=`` ``"hemorrhag|bleed|epistaxis|menorrhagia|bruising|prothrombin|thromboplastin"``,`\
`  ``"Thrombosis"``               ``=`` ``"thrombo(sis|phlebitis)|embolism"``,`\
`  ``"Reproductive & gonadal"``   ``=`` ``"gonad|puberty|genital|test[ei]|amenorrh|menstrua|androgen"``,`\
`  ``"Calcium & mineral"``        ``=`` ``"calc|phosphat|parathyroid|vitamin|alkaline|nephrolith"``,`\
`  ``"Skeletal & dental"``        ``=`` ``"bone|skelet|rickets|bowing|bossing|fractur|osteo|epiphys|metaphys|fontanel|sutur|rib|costochondral|genu|scoliosis|teeth|dental|enamel|occiput|cephaly|wrist|ankle|trabecul|cortex|stature"``,`\
`  ``"Neuromuscular & growth"``   ``=`` ``"seizure|hypotonia|motor|gait|muscle|walking|standing|irritab|neurodevelop|anosmia|growth|thrive|body weight"`\
`)`\
\
`assign_domain`` ``<-`` ``function``(``phenotype_name``)`` ``{`\
`  ``domain`` ``<-`` `[`rep`](https://rdrr.io/r/base/rep.html)`(``"Other"``, `[`length`](https://rdrr.io/r/base/length.html)`(``phenotype_name``)``)`\
`  ``for`` ``(``rule`` ``in`` `[`rev`](https://rdrr.io/r/base/rev.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``domain_rules``)``)``)`` ``{`\
`    ``domain``[`[`grepl`](https://rdrr.io/r/base/grep.html)`(``domain_rules``[[``rule``]``]``, ``phenotype_name``)``]`` ``<-`` ``rule`\
`  ``}`\
`  ``domain`\
`}`\
\
`specific_phenotypes`` ``<-`` ``specific_phenotypes`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(``domain ``=`` ``assign_domain``(``phenotype_name``)``,`\
`         drug_target ``=`` `[`paste0`](https://rdrr.io/r/base/paste.html)`(``drug_name``, ``" ("``, ``gene_symbol``, ``")"``)``)`\
\
`domain_counts`` ``<-`` ``specific_phenotypes`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`count`](https://dplyr.tidyverse.org/reference/count.html)`(``drug_target``, ``domain``)`\
\
`domain_counts`\
`#> ``# A tibble: 11 × 3`\
`#>    drug_target        domain                     n`\
`#>    ``<chr>``              ``<chr>``                  ``<int>`\
`#> `` 1`` Bivalirudin (F2)   Bleeding & coagulation    12`\
`#> `` 2`` Bivalirudin (F2)   Other                      1`\
`#> `` 3`` Bivalirudin (F2)   Reproductive & gonadal     2`\
`#> `` 4`` Bivalirudin (F2)   Thrombosis                 6`\
`#> `` 5`` Calcitriol (VDR)   Calcium & mineral         10`\
`#> `` 6`` Calcitriol (VDR)   Neuromuscular & growth    15`\
`#> `` 7`` Calcitriol (VDR)   Other                      5`\
`#> `` 8`` Calcitriol (VDR)   Skeletal & dental         40`\
`#> `` 9`` Leuprolide (GNRH1) Neuromuscular & growth     2`\
`#> ``10`` Leuprolide (GNRH1) Reproductive & gonadal     4`\
`#> ``11`` Leuprolide (GNRHR) Reproductive & gonadal    11`

The plot below shows each target’s phenotype profile.

\
`domain_levels`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``domain_rules``)``, ``"Other"``)`\
\
`tidy_to_matrix`` ``<-`` ``function``(``counts``)`` ``{`\
`  ``targets`` ``<-`` `[`sort`](https://rdrr.io/r/base/sort.html)`(`[`unique`](https://rdrr.io/r/base/unique.html)`(``counts``$``drug_target``)``)`\
`  ``m`` ``<-`` `[`matrix`](https://rdrr.io/r/base/matrix.html)`(``0``, nrow ``=`` `[`length`](https://rdrr.io/r/base/length.html)`(``domain_levels``)``, ncol ``=`` `[`length`](https://rdrr.io/r/base/length.html)`(``targets``)``,`\
`              dimnames ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``domain_levels``, ``targets``)``)`\
`  ``m``[`[`cbind`](https://rdrr.io/r/base/cbind.html)`(``counts``$``domain``, ``counts``$``drug_target``)``]`` ``<-`` ``counts``$``n`\
`  `[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(``m``)`\
`}`\
\
[`canvasXpress`](https://rdrr.io/pkg/canvasXpress/man/canvasXpress.html)`(`\
`  data             ``=`` ``tidy_to_matrix``(``domain_counts``)``,`\
`  graphType        ``=`` ``"Stacked"``,`\
`  graphOrientation ``=`` ``"horizontal"``,`\
`  title            ``=`` ``"Mendelian phenotypes of drug target genes"``,`\
`  subtitle         ``=`` ``"Specific HPO terms per target, by clinical domain"``,`\
`  xAxisTitle       ``=`` ``"Number of HPO terms"``,`\
`  colorScheme      ``=`` ``"Tableau"``,`\
`  legendPosition   ``=`` ``"right"``,`\
`  showSampleNames  ``=`` ``TRUE`\
`)`

Each target has a distinct profile: *F2* is dominated by bleeding and
thrombosis, the GnRH axis genes by reproductive phenotypes, and *VDR* by
skeletal and mineral phenotypes.

## 5. Interpret the phenotypes using the direction of drug action

HPO tells us what happens when a gene is altered, mostly by loss of
function. It does not tell us whether a drug mimics or opposes that
change. That depends on the drug’s action on the target.

For bivalirudin, the action comes from the parsed DrugBank record. Each
CETT action row carries its `drugbank_id`, so we can read the action for
this drug alone:

\
`bivalirudin``$``cett``$``targets``$``actions`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`left_join`](https://dplyr.tidyverse.org/reference/mutate-joins.html)`(`[`select`](https://dplyr.tidyverse.org/reference/select.html)`(``bivalirudin``$``cett``$``targets``$``general_information``,`\
`                   ``target_id``, ``drugbank_id``, target_name ``=`` ``name``)``,`\
`            by ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"target_id"``, ``"drugbank_id"``)``)`\
`#> ``# A tibble: 1 × 4`\
`#>   action    target_id drugbank_id target_name`\
`#>   ``<chr>``     ``<chr>``     ``<chr>``       ``<chr>``      `\
`#> ``1`` inhibitor BE0000048 DB00006     Prothrombin`

The `two_drugs` sample was saved before CETT actions carried a
`drugbank_id`, so its actions table cannot be attributed to a single
drug. For leuprolide and calcitriol we write down the mode of action
from their DrugBank entries and their known pharmacology:

\
`drug_direction`` ``<-`` ``tibble``::`[`tribble`](https://tibble.tidyverse.org/reference/tribble.html)`(`\
`  ``~``drug_name``,    ``~``gene_symbol``, ``~``action``,     ``~``net_effect_on_target``,`\
`  ``"Bivalirudin"``, ``"F2"``,         ``"inhibitor"``, ``"loss of function"``,`\
`  ``"Leuprolide"``,  ``"GNRHR"``,      ``"agonist"``,   ``"loss of function (desensitisation)"``,`\
`  ``"Leuprolide"``,  ``"GNRH1"``,      ``"analogue"``,  ``"loss of function (desensitisation)"``,`\
`  ``"Calcitriol"``,  ``"VDR"``,        ``"agonist"``,   ``"gain of function"`\
`)`\
`drug_direction`\
`#> ``# A tibble: 4 × 4`\
`#>   drug_name   gene_symbol action    net_effect_on_target              `\
`#>   ``<chr>``       ``<chr>``       ``<chr>``     ``<chr>``                             `\
`#> ``1`` Bivalirudin F2          inhibitor loss of function                  `\
`#> ``2`` Leuprolide  GNRHR       agonist   loss of function (desensitisation)`\
`#> ``3`` Leuprolide  GNRH1       analogue  loss of function (desensitisation)`\
`#> ``4`` Calcitriol  VDR         agonist   gain of function`

Leuprolide is a receptor agonist, but continuous exposure desensitises
the GnRH receptor and shuts down the pituitary–gonadal axis. Its net
effect is therefore similar to losing the receptor.

Now we look at the domains that best represent each target:

\
`key_domains`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Bleeding & coagulation"``, ``"Thrombosis"``,`\
`                 ``"Reproductive & gonadal"``, ``"Calcium & mineral"``)`\
\
`specific_phenotypes`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``domain`` `[`%in%`](https://rdrr.io/r/base/match.html)` ``key_domains``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``drug_target``, ``domain``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(``n_terms  ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`            examples ``=`` `[`paste`](https://rdrr.io/r/base/paste.html)`(`[`head`](https://rdrr.io/r/utils/head.html)`(`[`sort`](https://rdrr.io/r/base/sort.html)`(``phenotype_name``)``, ``5``)``, collapse ``=`` ``"; "``)``,`\
`            .groups  ``=`` ``"drop"``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`arrange`](https://dplyr.tidyverse.org/reference/arrange.html)`(``drug_target``, `[`desc`](https://dplyr.tidyverse.org/reference/desc.html)`(``n_terms``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  ``knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(``)`

| drug_target | domain | n_terms | examples |
|:---|:---|---:|:---|
| Bivalirudin (F2) | Bleeding & coagulation | 12 | bruising susceptibility; epistaxis; gastrointestinal hemorrhage; gingival bleeding; internal hemorrhage |
| Bivalirudin (F2) | Thrombosis | 6 | cerebral venous thrombosis; deep venous thrombosis; pulmonary embolism; recurrent thrombophlebitis; thrombophlebitis |
| Bivalirudin (F2) | Reproductive & gonadal | 2 | menstrual irregularities; puberty and gonadal disorders |
| Calcitriol (VDR) | Calcium & mineral | 10 | elevated alkaline phosphatase; elevated circulating parathyroid hormone (pth) level; hyperparathyroidism; hypocalcemia; hypocalcemic seizures |
| Leuprolide (GNRH1) | Reproductive & gonadal | 4 | delayed puberty; hypogonadism; hypogonadotrophic hypogonadism; puberty and gonadal disorders |
| Leuprolide (GNRHR) | Reproductive & gonadal | 11 | amenorrhea; androgen insufficiency; aplasia/hypoplasia of the testes; decreased testicular size; external genital hypoplasia |

The two reproductive terms for *F2* (*menstrual irregularities* and
*puberty and gonadal disorders*) are most likely ancestors of
*menorrhagia* that the propagation added. They reflect bleeding, not a
separate reproductive effect.

### Bivalirudin and *F2*: phenotypes predict the main adverse effect

Bivalirudin inhibits thrombin, so it mimics loss of *F2* function.
Prothrombin deficiency causes bleeding: epistaxis, gingival and
gastrointestinal haemorrhage, and prolonged prothrombin and partial
thromboplastin times. Bleeding is the main adverse effect of
bivalirudin, and a prolonged clotting time is how its effect is
monitored. The thrombosis terms come from the gain-of-function variant
(prothrombin G20210A). They describe the state that the drug is given to
oppose, not a predicted adverse effect.

### Leuprolide and the GnRH axis: phenotypes predict the therapeutic effect

Loss of *GNRHR* or *GNRH1* causes hypogonadotropic hypogonadism,
androgen insufficiency, amenorrhoea and delayed puberty. Leuprolide
causes the same state in patients on purpose. It is the basis of
androgen deprivation therapy in prostate cancer and of its use in
endometriosis and central precocious puberty. It also explains the
drug’s hypogonadal adverse effects. *GNRH1* alone also adds *anosmia*.
Anosmia belongs to the Kallmann form of hypogonadotropic hypogonadism,
where GnRH neurons and olfactory neurons fail to develop. The term is
probably attached to *GNRH1* through a disease entry that covers
hypogonadism “with or without anosmia”. It reflects development, not
GnRH signalling, so it is not expected from leuprolide. Checks like this
are part of reading gene-level annotations.

### Calcitriol and *VDR*: the direction is reversed

Loss of *VDR* causes hereditary vitamin D–resistant rickets: rickets,
hypocalcaemia, hypophosphataemia, secondary hyperparathyroidism and
alopecia. Calcitriol activates the receptor, so these phenotypes do not
predict its adverse effects. They describe the deficiency state that
calcitriol treats. The main adverse effects of calcitriol,
hypercalcaemia and hypercalciuria, come from too much receptor activity,
and the loss-of-function annotations do not contain them.

## 6. Compare the phenotype profiles

The bar chart shows how many terms each target has; *VDR* dominates
because vitamin D-resistant rickets is a multi-system disease that is
described in detail. To compare the *composition* of the profiles, we
convert the counts to the share of each target’s specific terms that
fall in each domain.

\
`domain_share`` ``<-`` ``domain_counts`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``drug_target``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(``n ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(``100`` ``*`` ``n`` ``/`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``n``)``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`ungroup`](https://dplyr.tidyverse.org/reference/group_by.html)`(``)`\
\
[`canvasXpress`](https://rdrr.io/pkg/canvasXpress/man/canvasXpress.html)`(`\
`  data                      ``=`` `[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(`[`t`](https://rdrr.io/r/base/t.html)`(``tidy_to_matrix``(``domain_share``)``)``)``,`\
`  graphType                 ``=`` ``"Heatmap"``,`\
`  title                     ``=`` ``"Phenotype profile of each drug target"``,`\
`  subtitle                  ``=`` ``"Share of specific HPO terms (%)"``,`\
`  colorSpectrum             ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"white"``, ``"#08519c"``)``,`\
`  showHeatmapIndicator      ``=`` ``TRUE``,`\
`  heatmapIndicatorPosition  ``=`` ``"right"``,`\
`  heatmapIndicatorHistogram ``=`` ``FALSE``,`\
`  samplesClustered          ``=`` ``FALSE``,`\
`  variablesClustered        ``=`` ``FALSE``,`\
`  showSampleNames           ``=`` ``TRUE``,`\
`  showVariableNames         ``=`` ``TRUE`\
`)`

The profiles hardly overlap. Each target points to one organ system, and
that system matches the drug’s known pharmacology: haemostasis for
bivalirudin, the reproductive axis for leuprolide, and bone and mineral
metabolism for calcitriol. The two GnRH axis genes have similar
profiles, as expected for a ligand and its receptor.

## Conclusion

Linking DrugBank targets to HPO phenotypes takes three calls:
[`parseHPO()`](https://docs.ropensci.org/dbparser/reference/parseHPO.md),
[`parseDrugBank()`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md)
and
[`merge_drugbank_hpo()`](https://docs.ropensci.org/dbparser/reference/merge_drugbank_hpo.md).
In this example the Mendelian phenotypes of the target genes agreed with
known pharmacology once the direction of drug action was taken into
account:

1.  For an **inhibitor** (bivalirudin), the loss-of-function phenotypes
    predict the main **adverse effect**, bleeding.
2.  For a drug whose net effect is **suppression** (leuprolide), they
    predict the **therapeutic effect**, hypogonadism.
3.  For an **agonist** (calcitriol), they describe the **disease being
    treated**, and the adverse effects lie in the opposite direction.

Before using these annotations to anticipate effects for a new compound,
check the direction of action. Also treat genes without annotations
(*HOXA10* here) as unknown, not as safe.
