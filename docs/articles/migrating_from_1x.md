# Migrating from dbparser 1.x

dbparser 2.x changed how DrugBank is parsed and renamed many columns.
Code written for 1.x fails on the old names: for example,
`cett$targets$general_information` has `target_id` and `drugbank_id`,
where 1.x’s
[`targets()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md)
returned `id` and `parent_key`. This page lists every renamed column.

## What changed

**One call instead of one function per table.** In 1.x you loaded the
file with
[`read_drugbank_xml_db()`](https://docs.ropensci.org/dbparser/reference/read_drugbank_xml_db.md)
and then called one exported function per table, such as
[`targets()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md)
or
[`drug_salts()`](https://docs.ropensci.org/dbparser/reference/drug_salts.md).
In 2.x,
[`parseDrugBank()`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md)
reads the file and returns a `dvobject`, a nested list of tibbles; its
`drug_options`, `references_options`, `cett_options`, `parse_salts` and
`parse_products` arguments choose the tables. The table functions of 1.x
are no longer exported.

**Column names.** The changes follow a few patterns:

- the key to the parent record is named after what it holds:
  `parent_key`, `parent_id` and `primary_key` became `drugbank_id`, or
  `carrier_id`, `enzyme_id`, `target_id`, `transporter_id` in the
  carrier, enzyme, target and transporter (CETT) tables;
- the CETT tables’ own `id` became `carrier_id`, `enzyme_id`,
  `target_id`, `transporter_id` and, for polypeptides, `polypeptide_id`;
- hyphens became underscores (`ref-id` is `ref_id`, `mesh-id` is
  `mesh_id`);
- the CETT actions and polypeptides tables gained a `drugbank_id`
  column.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dbparser`](https://docs.ropensci.org/dbparser/)`)`\
\
`drugbank`` ``<-`` `[`parseDrugBank`](https://docs.ropensci.org/dbparser/reference/parseDrugBank.md)`(`\
`  `[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"extdata"``, ``"drugbank_record_small_molecule.xml"``,`\
`              package ``=`` ``"dbparser"``)``,`\
`  cett_options ``=`` ``"targets"``)`\
\
[`names`](https://rdrr.io/r/base/names.html)`(``drugbank``$``cett``$``targets``$``general_information``)`\
`#> [1] "target_id"    "name"         "organism"     "known_action" "position"    `\
`#> [6] "drugbank_id"`

## Renamed columns

The table lists each 1.x table function, where its table is in the 2.x
`dvobject`, and each column whose name changed. Columns not listed kept
their name, and tables not listed
([`drug_classification()`](https://docs.ropensci.org/dbparser/reference/drug_classification.md),
[`drug_pharmacology()`](https://docs.ropensci.org/dbparser/reference/drug_pharmacology.md),
[`drug_food_interactions()`](https://docs.ropensci.org/dbparser/reference/drug_food_interactions.md),
[`drug_affected_organisms()`](https://docs.ropensci.org/dbparser/reference/drug_affected_organisms.md))
kept all their columns.

| 1.x function | 2.x table | 1.x column | 2.x column |
|----|----|----|----|
| [`drug_general_information()`](https://docs.ropensci.org/dbparser/reference/drug_general_information.md) | `drugs$general_information` | `primary_key` | `drugbank_id` |
| [`drug_syn()`](https://docs.ropensci.org/dbparser/reference/drug_syn.md) | `drugs$synonyms` | `drugbank-id` | `drugbank_id` |
| [`drug_intern_brand()`](https://docs.ropensci.org/dbparser/reference/drug_intern_brand.md) | `drugs$international_brands` | `drugbank-id` | `drugbank_id` |
| [`drug_mixtures()`](https://docs.ropensci.org/dbparser/reference/drug_mixtures.md) | `drugs$mixtures` | `parent_key` | `drugbank_id` |
| [`drug_packagers()`](https://docs.ropensci.org/dbparser/reference/drug_packagers.md) | `drugs$packagers` | `parent_key` | `drugbank_id` |
| [`drug_manufacturers()`](https://docs.ropensci.org/dbparser/reference/drug_manufacturers.md) | `drugs$manufacturers` | `drugbank-id` | `drugbank_id` |
| [`drug_prices()`](https://docs.ropensci.org/dbparser/reference/drug_prices.md) | `drugs$prices` | `parent_key` | `drugbank_id` |
| [`drug_categories()`](https://docs.ropensci.org/dbparser/reference/drug_categories.md) | `drugs$categories` | `mesh-id` | `mesh_id` |
| [`drug_categories()`](https://docs.ropensci.org/dbparser/reference/drug_categories.md) | `drugs$categories` | `parent_key` | `drugbank_id` |
| [`drug_dosages()`](https://docs.ropensci.org/dbparser/reference/drug_dosages.md) | `drugs$dosages` | `parent_key` | `drugbank_id` |
| [`drug_atc_codes()`](https://docs.ropensci.org/dbparser/reference/drug_atc_codes.md) | `drugs$atc_codes` | `drugbank-id` | `drugbank_id` |
| [`drug_patents()`](https://docs.ropensci.org/dbparser/reference/drug_patents.md) | `drugs$patents` | `pediatric-extension` | `pediatric_extension` |
| [`drug_patents()`](https://docs.ropensci.org/dbparser/reference/drug_patents.md) | `drugs$patents` | `parent_key` | `drugbank_id` |
| [`drug_interactions()`](https://docs.ropensci.org/dbparser/reference/drug_interactions.md) | `drugs$drug_interactions` | `drugbank-id` | `target_drugbank_id` |
| [`drug_interactions()`](https://docs.ropensci.org/dbparser/reference/drug_interactions.md) | `drugs$drug_interactions` | `parent_key` | `drugbank_id` |
| [`drug_sequences()`](https://docs.ropensci.org/dbparser/reference/drug_sequences.md) | `drugs$sequences` | `parent_key` | `drugbank_id` |
| [`drug_calc_prop()`](https://docs.ropensci.org/dbparser/reference/drug_calc_prop.md) | `drugs$calculated_properties` | `parent_key` | `drugbank_id` |
| [`drug_exp_prop()`](https://docs.ropensci.org/dbparser/reference/drug_exp_prop.md) | `drugs$experimental_properties` | `parent_key` | `drugbank_id` |
| [`drug_ex_identity()`](https://docs.ropensci.org/dbparser/reference/drug_ex_identity.md) | `drugs$external_identifiers` | `parent_key` | `drugbank_id` |
| [`drug_pathway()`](https://docs.ropensci.org/dbparser/reference/drug_pathway.md) | `drugs$pathway$general_information` | `parent_key` | `drugbank_id` |
| [`drug_pathway_drugs()`](https://docs.ropensci.org/dbparser/reference/drug_pathway_drugs.md) | `drugs$pathway$pathway_drugs` | `drugbank-id` | `drugbank_id` |
| [`drug_pathway_drugs()`](https://docs.ropensci.org/dbparser/reference/drug_pathway_drugs.md) | `drugs$pathway$pathway_drugs` | `parent_key` | `smpdb_id` |
| [`drug_pathway_enzyme()`](https://docs.ropensci.org/dbparser/reference/drug_pathway_enzyme.md) | `drugs$pathway$pathway_enzyme` | `pathway_id` | `smpdb_id` |
| [`drug_reactions()`](https://docs.ropensci.org/dbparser/reference/drug_reactions.md) | `drugs$reactions$general_information` | `parent_key` | `drugbank_id` |
| [`drug_groups()`](https://docs.ropensci.org/dbparser/reference/drug_groups.md) | `drugs$groups` | `drugbank-id` | `drugbank_id` |
| [`drug_external_links()`](https://docs.ropensci.org/dbparser/reference/drug_external_links.md) | `drugs$external_links` | `parent_key` | `drugbank_id` |
| [`drugs_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$drugs$articles` | `pubmed-id` | `pubmed_id` |
| [`drugs_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$drugs$articles` | `parent_key` | `drugbank_id` |
| [`drugs_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$drugs$articles` | `ref-id` | `ref_id` |
| [`drugs_links()`](https://docs.ropensci.org/dbparser/reference/links.md) | `references$drugs$links` | `parent_key` | `drugbank_id` |
| [`drugs_links()`](https://docs.ropensci.org/dbparser/reference/links.md) | `references$drugs$links` | `ref-id` | `ref_id` |
| [`carriers_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$carriers$articles` | `ref-id` | `ref_id` |
| [`carriers_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$carriers$articles` | `pubmed-id` | `pubmed_id` |
| [`carriers_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$carriers$articles` | `parent_key` | `carrier_id` |
| [`enzymes_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$enzymes$articles` | `ref-id` | `ref_id` |
| [`enzymes_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$enzymes$articles` | `pubmed-id` | `pubmed_id` |
| [`enzymes_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$enzymes$articles` | `parent_key` | `enzyme_id` |
| [`targets_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$targets$articles` | `pubmed-id` | `pubmed_id` |
| [`targets_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$targets$articles` | `parent_key` | `target_id` |
| [`targets_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$targets$articles` | `ref-id` | `ref_id` |
| [`targets_links()`](https://docs.ropensci.org/dbparser/reference/links.md) | `references$targets$links` | `ref-id` | `ref_id` |
| [`targets_links()`](https://docs.ropensci.org/dbparser/reference/links.md) | `references$targets$links` | `parent_key` | `target_id` |
| [`transporters_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$transporters$articles` | `ref-id` | `ref_id` |
| [`transporters_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$transporters$articles` | `pubmed-id` | `pubmed_id` |
| [`transporters_articles()`](https://docs.ropensci.org/dbparser/reference/articles.md) | `references$transporters$articles` | `parent_key` | `transporter_id` |
| [`carriers()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$carriers$general_information` | `id` | `carrier_id` |
| [`carriers()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$carriers$general_information` | `parent_key` | `drugbank_id` |
| [`carriers_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$carriers$actions` | `parent_id` | `carrier_id` |
| [`carriers_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$carriers$actions` | (new) | `drugbank_id` |
| [`carriers_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$carriers$polypeptides$general_information` | `id` | `polypeptide_id` |
| [`carriers_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$carriers$polypeptides$general_information` | `parent_id` | `carrier_id` |
| [`carriers_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$carriers$polypeptides$general_information` | (new) | `drugbank_id` |
| [`carriers_polypep_ex_ident()`](https://docs.ropensci.org/dbparser/reference/cett_ex_identity_doc.md) | `cett$carriers$polypeptides$external_identy` | `parent_key` | `carrier_id` |
| [`carriers_polypeptides_syn()`](https://docs.ropensci.org/dbparser/reference/cett_poly_syn_doc.md) | `cett$carriers$polypeptides$synonyms` | `parent_key` | `carrier_id` |
| [`carriers_polypeptides_pfams()`](https://docs.ropensci.org/dbparser/reference/cett_poly_pfms_doc.md) | `cett$carriers$polypeptides$pfams` | `parent_key` | `carrier_id` |
| [`carriers_polypeptides_go()`](https://docs.ropensci.org/dbparser/reference/cett_go_doc.md) | `cett$carriers$polypeptides$go` | `parent_key` | `carrier_id` |
| [`enzymes()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$enzymes$general_information` | `id` | `enzyme_id` |
| [`enzymes()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$enzymes$general_information` | `parent_key` | `drugbank_id` |
| [`enzymes()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$enzymes$general_information` | `inhibition-strength` | `inhibition_strength` |
| [`enzymes()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$enzymes$general_information` | `induction-strength` | `induction_strength` |
| [`enzymes_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$enzymes$actions` | `parent_id` | `enzyme_id` |
| [`enzymes_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$enzymes$actions` | (new) | `drugbank_id` |
| [`enzymes_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$enzymes$polypeptides$general_information` | `id` | `polypeptide_id` |
| [`enzymes_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$enzymes$polypeptides$general_information` | `parent_id` | `enzyme_id` |
| [`enzymes_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$enzymes$polypeptides$general_information` | (new) | `drugbank_id` |
| [`enzymes_polypep_ex_ident()`](https://docs.ropensci.org/dbparser/reference/cett_ex_identity_doc.md) | `cett$enzymes$polypeptides$external_identy` | `parent_key` | `enzyme_id` |
| [`enzymes_polypeptides_syn()`](https://docs.ropensci.org/dbparser/reference/cett_poly_syn_doc.md) | `cett$enzymes$polypeptides$synonyms` | `parent_key` | `enzyme_id` |
| [`enzymes_polypeptides_pfams()`](https://docs.ropensci.org/dbparser/reference/cett_poly_pfms_doc.md) | `cett$enzymes$polypeptides$pfams` | `parent_key` | `enzyme_id` |
| [`enzymes_polypeptides_go()`](https://docs.ropensci.org/dbparser/reference/cett_go_doc.md) | `cett$enzymes$polypeptides$go` | `parent_key` | `enzyme_id` |
| [`targets()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$targets$general_information` | `id` | `target_id` |
| [`targets()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$targets$general_information` | `parent_key` | `drugbank_id` |
| [`targets_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$targets$actions` | `parent_id` | `target_id` |
| [`targets_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$targets$actions` | (new) | `drugbank_id` |
| [`targets_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$targets$polypeptides$general_information` | `id` | `polypeptide_id` |
| [`targets_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$targets$polypeptides$general_information` | `parent_id` | `target_id` |
| [`targets_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$targets$polypeptides$general_information` | (new) | `drugbank_id` |
| [`targets_polypep_ex_ident()`](https://docs.ropensci.org/dbparser/reference/cett_ex_identity_doc.md) | `cett$targets$polypeptides$external_identy` | `parent_key` | `target_id` |
| [`targets_polypeptides_syn()`](https://docs.ropensci.org/dbparser/reference/cett_poly_syn_doc.md) | `cett$targets$polypeptides$synonyms` | `parent_key` | `target_id` |
| [`targets_polypeptides_pfams()`](https://docs.ropensci.org/dbparser/reference/cett_poly_pfms_doc.md) | `cett$targets$polypeptides$pfams` | `parent_key` | `target_id` |
| [`targets_polypeptides_go()`](https://docs.ropensci.org/dbparser/reference/cett_go_doc.md) | `cett$targets$polypeptides$go` | `parent_key` | `target_id` |
| [`transporters()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$transporters$general_information` | `id` | `transporter_id` |
| [`transporters()`](https://docs.ropensci.org/dbparser/reference/cett_doc.md) | `cett$transporters$general_information` | `parent_key` | `drugbank_id` |
| [`transporters_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$transporters$actions` | `parent_id` | `transporter_id` |
| [`transporters_actions()`](https://docs.ropensci.org/dbparser/reference/cett_actions_doc.md) | `cett$transporters$actions` | (new) | `drugbank_id` |
| [`transporters_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$transporters$polypeptides$general_information` | `id` | `polypeptide_id` |
| [`transporters_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$transporters$polypeptides$general_information` | `parent_id` | `transporter_id` |
| [`transporters_polypeptides()`](https://docs.ropensci.org/dbparser/reference/cett_poly_doc.md) | `cett$transporters$polypeptides$general_information` | (new) | `drugbank_id` |
| [`transporters_polypep_ex_ident()`](https://docs.ropensci.org/dbparser/reference/cett_ex_identity_doc.md) | `cett$transporters$polypeptides$external_identy` | `parent_key` | `transporter_id` |
| [`transporters_polypeptides_syn()`](https://docs.ropensci.org/dbparser/reference/cett_poly_syn_doc.md) | `cett$transporters$polypeptides$synonyms` | `parent_key` | `transporter_id` |
| [`transporters_polypeptides_pfams()`](https://docs.ropensci.org/dbparser/reference/cett_poly_pfms_doc.md) | `cett$transporters$polypeptides$pfams` | `parent_key` | `transporter_id` |
| [`transporters_polypeptides_go()`](https://docs.ropensci.org/dbparser/reference/cett_go_doc.md) | `cett$transporters$polypeptides$go` | `parent_key` | `transporter_id` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `ndc-id` | `ndc_id` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `ndc-product-code` | `ndc_product_code` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `dpd-id` | `dpd_id` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `ema-product-code` | `ema_product_code` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `ema-ma-number` | `ema_ma_number` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `started-marketing-on` | `started_marketing_on` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `ended-marketing-on` | `ended_marketing_on` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `dosage-form` | `dosage_form` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `fda-application-number` | `fda_application_number` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `over-the-counter` | `over_the_counter` |
| [`drug_products()`](https://docs.ropensci.org/dbparser/reference/drug_products.md) | `products` | `parent_key` | `drugbank_id` |

## Tables with no example data

None of the example records bundled with the package has these nodes, so
their 1.x columns could not be compared. In 1.x such tables kept
DrugBank’s hyphenated element names and a `parent_key` column; the 2.x
columns are:

| 1.x function | 2.x table | 2.x columns |
|----|----|----|
| [`drug_reactions_enzymes()`](https://docs.ropensci.org/dbparser/reference/drug_reactions_enzymes.md) | `drugs$reactions$reactions_enzymes` | `enzyme_id`, `name`, `uniprot_id` |
| [`drug_snp_effects()`](https://docs.ropensci.org/dbparser/reference/drug_snp_effects.md) | `drugs$snp_effects` | `protein_name`, `gene_symbol`, `uniprot_id`, `rs_id`, `allele`, `defining_change`, `description`, `pubmed_id`, `drugbank_id` |
| [`drug_snp_adverse_reactions()`](https://docs.ropensci.org/dbparser/reference/drug_snp_adverse_reactions.md) | `drugs$snp_adverse_reactions` | `protein_name`, `gene_symbol`, `uniprot_id`, `rs_id`, `allele`, `adverse_reaction`, `description`, `pubmed_id`, `drugbank_id` |
| [`drug_pdb_entries()`](https://docs.ropensci.org/dbparser/reference/drug_pdb_entries.md) | `drugs$pdb_entries` | `pdb_entry`, `drugbank_id` |
| [`drug_ahfs_codes()`](https://docs.ropensci.org/dbparser/reference/drug_ahfs_codes.md) | `drugs$ahfs_codes` | `ahfs_code`, `drugbank_id` |
| [`drugs_textbooks()`](https://docs.ropensci.org/dbparser/reference/books.md) | `references$drugs$books` | `ref_id`, `isbn`, `citation`, `drugbank_id` |
| [`drugs_attachments()`](https://docs.ropensci.org/dbparser/reference/attachments.md) | `references$drugs$attachments` | `ref_id`, `title`, `url`, `drugbank_id` |
| [`carriers_textbooks()`](https://docs.ropensci.org/dbparser/reference/books.md) | `references$carriers$books` | `ref_id`, `isbn`, `citation`, `carrier_id` |
| [`carriers_links()`](https://docs.ropensci.org/dbparser/reference/links.md) | `references$carriers$links` | `ref_id`, `title`, `url`, `carrier_id` |
| [`carriers_attachments()`](https://docs.ropensci.org/dbparser/reference/attachments.md) | `references$carriers$attachments` | `ref_id`, `title`, `url`, `carrier_id` |
| [`enzymes_textbooks()`](https://docs.ropensci.org/dbparser/reference/books.md) | `references$enzymes$books` | `ref_id`, `isbn`, `citation`, `enzyme_id` |
| [`enzymes_links()`](https://docs.ropensci.org/dbparser/reference/links.md) | `references$enzymes$links` | `ref_id`, `title`, `url`, `enzyme_id` |
| [`enzymes_attachments()`](https://docs.ropensci.org/dbparser/reference/attachments.md) | `references$enzymes$attachments` | `ref_id`, `title`, `url`, `enzyme_id` |
| [`targets_textbooks()`](https://docs.ropensci.org/dbparser/reference/books.md) | `references$targets$books` | `ref_id`, `isbn`, `citation`, `target_id` |
| [`targets_attachments()`](https://docs.ropensci.org/dbparser/reference/attachments.md) | `references$targets$attachments` | `ref_id`, `title`, `url`, `target_id` |
| [`transporters_textbooks()`](https://docs.ropensci.org/dbparser/reference/books.md) | `references$transporters$books` | `ref_id`, `isbn`, `citation`, `transporter_id` |
| [`transporters_links()`](https://docs.ropensci.org/dbparser/reference/links.md) | `references$transporters$links` | `ref_id`, `title`, `url`, `transporter_id` |
| [`transporters_attachments()`](https://docs.ropensci.org/dbparser/reference/attachments.md) | `references$transporters$attachments` | `ref_id`, `title`, `url`, `transporter_id` |
| [`drug_salts()`](https://docs.ropensci.org/dbparser/reference/drug_salts.md) | `salts` | `db_salt_id`, `name`, `unii`, `cas_number`, `inchikey`, `average_mass`, `monoisotopic_mass`, `smiles`, `inchi`, `formula`, `drugbank_id` |

## How this page was made

Nothing in the tables above was typed by hand. The script
`tools/migration_columns.R` in the package’s [source
repository](https://github.com/ropensci/dbparser) runs the DrugBank
parsers of dbparser 1.2.0, the last 1.x release, and of the current
version on the example records in `inst/extdata`, and compares the
column names of each table. The example records have no carriers or
transporters, so the script also reads a temporary copy of the
small-molecule record with its targets renamed to carriers, then to
transporters.

Since 2.3.1, a table whose node is absent from every record is a
zero-row tibble with the columns above, never an empty 0 x 0 tibble, so
code that selects these columns works on any DrugBank file.
