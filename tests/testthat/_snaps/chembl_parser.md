# the chembl_37 sample parses into the documented tables and columns

    Code
      for (table in sort(names(chembl))) {
        cat(table, ": ", paste(names(chembl[[table]]), collapse = ", "), "\n", sep = "")
      }
    Output
      component_class: component_id, protein_class_id, comp_class_id
      component_sequences: component_id, component_type, accession, sequence_md5sum, description, tax_id, organism, db_source, db_version
      compound_structures: molregno, standard_inchi, standard_inchi_key, canonical_smiles
      drug_mechanism: mec_id, record_id, molregno, mechanism_of_action, tid, site_id, action_type, direct_interaction, molecular_mechanism, disease_efficacy, mechanism_comment, selectivity_comment, binding_site_comment, variant_id
      drug_warning: warning_id, record_id, molregno, warning_type, warning_class, warning_description, warning_country, warning_year, efo_term, efo_id, efo_id_for_warning_class
      drug_warning_country: warning_id, molregno, warning_type, warning_year, country
      molecule_dictionary: molregno, pref_name, chembl_id, max_phase, therapeutic_flag, dosed_ingredient, structure_type, molecule_type, first_approval, oral, parenteral, topical, black_box_warning, natural_product, first_in_class, chirality, prodrug, inorganic_flag, usan_year, availability_type, usan_stem, polymer_flag, usan_substem, usan_stem_definition, withdrawn_flag, chemical_probe, orphan, veterinary
      molecule_hierarchy: molregno, parent_molregno, active_molregno
      molecule_synonyms: molregno, syn_type, molsyn_id, synonyms
      protein_classification: protein_class_id, parent_id, pref_name, short_name, protein_class_desc, definition, class_level
      target_components: tid, component_id, targcomp_id, homologue
      target_dictionary: tid, target_type, pref_name, tax_id, organism, chembl_id, species_group_flag

