# Expected columns of every DrugBank table, keyed by the parser's tibble_name.
#
# A node that no record in the file has (salts, SNP effects, carriers, ...)
# used to give a 0 x 0 tibble, which reads like a failed parse. Instead the
# parser returns a zero-row tibble with these columns, all character, as
# every DrugBank value is read as text.
#
# Sources: the column names the parsers return on the bundled sample records
# (inst/extdata/drugbank_record*.xml); for tables that no sample record has,
# the names set in the parser code or listed in its documentation. The test
# "DrugBank tables match their registered columns" checks the registry
# against the parsers.

drugbank_cett_columns <- function(cett_type) {
  id <- paste0(sub("s$", "", cett_type), "_id")
  general <- c(id, "name", "organism", "known_action", "position",
               "drugbank_id")
  if (cett_type == "enzymes") {
    general <- c(general, "inhibition_strength", "induction_strength")
  }
  columns <- list(
    general,
    c("action", id, "drugbank_id"),
    c("polypeptide_id", "source", "name", "general_function",
      "specific_function", "gene_name", "locus", "cellular_location",
      "transmembrane_regions", "signal_regions", "theoretical_pi",
      "molecular_weight", "chromosome_location", "organism",
      "organism_ncbi_taxonomy_id", "amino_acid_sequence",
      "amino_acid_format", "gene_sequence", "gene_format", id,
      "drugbank_id"),
    c("resource", "identifier", "polypeptide_id", id),
    c("synonym", "polypeptide_id", id),
    c("identifier", "name", "polypeptide_id", id),
    c("category", "description", "polypeptide_id", id)
  )
  names(columns) <- paste0(cett_type,
                           c("", "_actions", "_polypeptides",
                             "_polypeptides_ext_id", "_polypeptides_syn",
                             "_polypeptides_pfams", "_polypeptides_go"))
  columns
}

drugbank_references_columns <- function(prefix, id) {
  columns <- list(
    c("ref_id", "isbn", "citation", id),
    c("ref_id", "pubmed_id", "citation", id),
    c("ref_id", "title", "url", id),
    c("ref_id", "title", "url", id)
  )
  names(columns) <- paste0(prefix,
                           c("textbooks", "articles", "links", "attachments"))
  columns
}

drugbank_table_columns <- function() {
  snp <- c("protein_name", "gene_symbol", "uniprot_id", "rs_id", "allele")
  c(
    list(
      drug = c("drugbank_id", "other_keys", "type", "created", "updated",
               "name", "description", "cas_number", "unii", "average_mass",
               "monoisotopic_mass", "state", "synthesis_reference",
               "fda_label", "msds"),
      drug_classifications = c("description", "direct_parent", "kingdom",
                               "superclass", "class", "subclass",
                               "alternative_parents", "substituents",
                               "drugbank_id"),
      drug_syn = c("synonym", "language", "coder", "drugbank_id"),
      drugs_pharmacology = c("drugbank_id", "indication", "pharmacodynamics",
                             "mechanism_of_action", "toxicity", "metabolism",
                             "absorption", "half_life", "protein_binding",
                             "route_of_elimination",
                             "volume_of_distribution", "clearance"),
      drug_international_brands = c("brand", "company", "drugbank_id"),
      drug_mixtures = c("name", "ingredients", "drugbank_id"),
      drug_packagers = c("name", "url", "drugbank_id"),
      drug_manufacturers = c("manufacturer", "generic", "url", "drugbank_id"),
      drug_prices = c("description", "currency", "cost", "unit",
                      "drugbank_id"),
      drug_categories = c("category", "mesh_id", "drugbank_id"),
      drug_dosages = c("form", "route", "strength", "drugbank_id"),
      drug_atc_codes = c("atc_code", "level_1", "code_1", "level_2", "code_2",
                         "level_3", "code_3", "level_4", "code_4",
                         "drugbank_id"),
      drug_patents = c("number", "country", "approved", "expires",
                       "pediatric_extension", "drugbank_id"),
      drug_drug_interactions = c("target_drugbank_id", "name", "description",
                                 "drugbank_id"),
      drug_sequences = c("sequence", "format", "drugbank_id"),
      drug_calculated_properties = c("kind", "value", "source",
                                     "drugbank_id"),
      drug_experimental_properties = c("kind", "value", "source",
                                       "drugbank_id"),
      drug_external_identifiers = c("resource", "identifier", "drugbank_id"),
      drug_external_links = c("resource", "url", "drugbank_id"),
      drug_pathway = c("smpdb_id", "name", "category", "drugbank_id"),
      drug_pathway_drugs = c("drugbank_id", "name", "smpdb_id"),
      drug_pathway_enzymes = c("enzyme", "smpdb_id"),
      drug_reactions = c("sequence", "left_drugbank_id", "left_drugbank_name",
                         "right_drugbank_id", "right_drugbank_name",
                         "drugbank_id"),
      drug_reactions_enzymes = c("enzyme_id", "name", "uniprot_id",
                                 "sequence", "left_drugbank_id",
                                 "right_drugbank_id", "drugbank_id"),
      drug_snp_effects = c(snp, "defining_change", "description",
                           "pubmed_id", "drugbank_id"),
      snp_adverse_reactions = c(snp, "adverse_reaction", "description",
                                "pubmed_id", "drugbank_id"),
      drug_food_interactions = c("food_interaction", "drugbank_id"),
      drug_pdb_entries = c("pdb_entry", "drugbank_id"),
      drug_ahfs_codes = c("ahfs_code", "drugbank_id"),
      drug_affected_organisms = c("affected_organism", "drugbank_id"),
      drug_groups = c("group", "drugbank_id"),
      drug_salts = c("db_salt_id", "name", "unii", "cas_number", "inchikey",
                     "average_mass", "monoisotopic_mass", "smiles", "inchi",
                     "formula", "drugbank_id"),
      drug_products = c("name", "labeller", "ndc_id", "ndc_product_code",
                        "dpd_id", "ema_product_code", "ema_ma_number",
                        "started_marketing_on", "ended_marketing_on",
                        "dosage_form", "strength", "route",
                        "fda_application_number", "generic",
                        "over_the_counter", "approved", "country", "source",
                        "drugbank_id")
    ),
    drugbank_references_columns("drugs_", "drugbank_id"),
    drugbank_references_columns("drug_carriers_", "carrier_id"),
    drugbank_references_columns("drug_enzymes_", "enzyme_id"),
    drugbank_references_columns("drug_targ_", "target_id"),
    drugbank_references_columns("drug_trans_", "transporter_id"),
    drugbank_cett_columns("carriers"),
    drugbank_cett_columns("enzymes"),
    drugbank_cett_columns("targets"),
    drugbank_cett_columns("transporters")
  )
}

# A zero-row tibble with the table's expected columns, all character; NULL
# for a table that has no registered columns.
empty_drugbank_table <- function(tibble_name) {
  columns <- drugbank_table_columns()[[tibble_name]]
  if (is.null(columns)) {
    return(NULL)
  }
  empty_columns        <- rep(list(character()), length(columns))
  names(empty_columns) <- columns
  as_tibble(empty_columns)
}
