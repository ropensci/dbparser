# Unlocking DrugBank: Parsing and Visualizing Mechanistic Data

## Introduction

The **DrugBank** database is the global gold standard for drug
information, containing rich data on chemical structures, pharmacology,
and molecular targets. However, the raw data is provided as a massive,
complex XML file that is difficult to use in statistical analysis.

`dbparser` solves this problem. It transforms that complex XML into a
**Drugverse Object (`dvobject`)**—a structured collection of R data
frames ready for analysis.

In this tutorial, we will demonstrate how to:

1.  Parse the database.
2.  Explore the data structure.
3.  Visualize key insights using `dplyr` and `canvasXpress`.

## 1. Loading Data

### The Parsing Workflow

In a real-world scenario, you would parse the full XML database
(downloaded from [DrugBank](https://go.drugbank.com/releases/latest))
using
[`parseDrugBank()`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md).

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
\
`# Parse the full XML file (this creates a dvobject)`\
`# drugbank_db <- parseDrugBank("drugbank_full_database.xml")`

### Loading Sample Data

For this vignette, we will load curated sample datasets included in the
package. These represent specific tables that would be found inside the
full `dvobject`.

\
[`suppressPackageStartupMessages`](https://rdrr.io/r/base/message.html)`(``{`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`tidyr`](https://tidyr.tidyverse.org)`)`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`tibble`](https://tibble.tidyverse.org/)`)`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`canvasXpress`](https://github.com/neuhausi/canvasXpress)`)`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
`}``)`\
\
`# Load sample tables representing parts of the parsed dvobject`\
`drugs`` ``<-`` `[`readRDS`](https://rdrr.io/r/base/readRDS.html)`(`[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"drugs.RDS"``, package ``=`` ``"dbparser"``)``)`\
`drug_groups`` ``<-`` `[`readRDS`](https://rdrr.io/r/base/readRDS.html)`(`[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"drug_groups.RDS"``, package ``=`` ``"dbparser"``)``)`\
`drug_targets_actions`` ``<-`` `[`readRDS`](https://rdrr.io/r/base/readRDS.html)`(`[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"targets_actions.RDS"``, package ``=`` ``"dbparser"``)``)`

## 2. Analysis: The Drug Landscape

What does the universe of approved drugs look like? Let’s analyze the
composition of the database by drug type (Small Molecule vs. Biotech).

\
`# Prepare data: Count drugs by type`\
`type_stat`` ``<-`` ``drugs`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``type``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(``Count ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`arrange`](https://dplyr.tidyverse.org/reference/arrange.html)`(`[`desc`](https://dplyr.tidyverse.org/reference/desc.html)`(``Count``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`column_to_rownames`](https://tibble.tidyverse.org/reference/rownames.html)`(``"type"``)`\
\
`# Visualize`\
[`canvasXpress`](https://rdrr.io/pkg/canvasXpress/man/canvasXpress.html)`(`\
`  data             ``=`` ``type_stat``,`\
`  graphType        ``=`` ``"Bar"``,`\
`  title            ``=`` ``"Composition of DrugBank: Drug Types"``,`\
`  showSampleNames  ``=`` ``FALSE``,`\
`  legendPosition   ``=`` ``"right"`\
`)`

## 3. Analysis: Approval Status

Drugs are categorized into groups such as “approved”, “investigational”,
or “experimental”. How does the complexity (Biotech vs. Small Molecule)
differ across these groups?

\
`# Prepare data: Cross-tabulate Type vs Group`\
`group_stat`` ``<-`` ``drugs`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`full_join`](https://dplyr.tidyverse.org/reference/mutate-joins.html)`(``drug_groups``, by ``=`` ``"drugbank_id"``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``type``, ``group``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(``count ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``, .groups ``=`` ``'drop'``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`pivot_wider`](https://tidyr.tidyverse.org/reference/pivot_wider.html)`(``names_from ``=`` ``group``, values_from ``=`` ``count``, values_fill ``=`` ``0``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`  `[`column_to_rownames`](https://tibble.tidyverse.org/reference/rownames.html)`(``"type"``)`\
\
`# Visualize with a Stacked Bar Chart`\
[`canvasXpress`](https://rdrr.io/pkg/canvasXpress/man/canvasXpress.html)`(`\
`  data           ``=`` ``group_stat``,`\
`  graphType      ``=`` ``"Stacked"``,`\
`  graphOrientation ``=`` ``"horizontal"``,`\
`  title          ``=`` ``"Drug Types by Approval Status"``,`\
`  xAxisTitle     ``=`` ``"Number of Drugs"``,`\
`  legendPosition ``=`` ``"bottom"``,`\
`  xAxis2Show     ``=`` ``FALSE`\
`)`

## 4. Analysis: Molecular Mechanisms

One of DrugBank’s most valuable features is the detailed information on
how drugs interact with their targets (Proteins, Enzymes, etc.). Are
drugs mostly inhibitors, agonists, or antagonists?

\
`# Prepare data: Top 10 most common Mechanisms of Action`\
`targetActionCounts`` ``<-`` ``drug_targets_actions`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`    `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``action``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`    `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(``Count ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`    `[`arrange`](https://dplyr.tidyverse.org/reference/arrange.html)`(`[`desc`](https://dplyr.tidyverse.org/reference/desc.html)`(``Count``)``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`    `[`slice_head`](https://dplyr.tidyverse.org/reference/slice.html)`(``n ``=`` ``10``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `\
`    `[`column_to_rownames`](https://tibble.tidyverse.org/reference/rownames.html)`(``"action"``)`\
\
`# Visualize`\
[`canvasXpress`](https://rdrr.io/pkg/canvasXpress/man/canvasXpress.html)`(`\
`  data            ``=`` ``targetActionCounts``,`\
`  graphType       ``=`` ``"Bar"``,`\
`  graphOrientation ``=`` ``"vertical"``,`\
`  colorBy         ``=`` ``"Count"``,`\
`  title           ``=`` ``"Top 10 Mechanisms of Action"``,`\
`  xAxisTitle      ``=`` ``"Number of Interactions"``,`\
`  showSampleNames ``=`` ``FALSE``,`\
`  legendPosition  ``=`` ``"none"`\
`)`

## 5. Next Steps: Integrated Pharmacovigilance

Now that you have mastered the mechanistic data in DrugBank, you can
combine it with real-world data!

`dbparser` now supports **OnSIDES** (Adverse Events) and **TWOSIDES**
(Drug-Drug Interactions).

Check out the **[Integrated Pharmacovigilance
Vignette](https://docs.ropensci.org/dbparser/articles/drugbank_nside.html)**
to learn how to merge these databases to perform polypharmacy risk
analysis.
