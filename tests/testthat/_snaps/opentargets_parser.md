# the 26.12 sample parses into the documented tables and columns

    Code
      str(schema[sort(names(schema))], list.len = 200)
    Output
      List of 14
       $ chemical_probe          :List of 4
        ..$ chemical_probe                  : chr [1:11] "targetFromSourceId" "drugFromSource" "drugFromSourceId" "drugId" ...
        ..$ chemical_probe_mechanismOfAction: chr [1:2] "chemical_probe_id" "mechanismOfAction"
        ..$ chemical_probe_origin           : chr [1:2] "chemical_probe_id" "origin"
        ..$ chemical_probe_urls             : chr [1:3] "chemical_probe_id" "niceName" "url"
       $ clinical_indication     :List of 2
        ..$ clinical_indication                  : chr [1:4] "id" "maxClinicalStage" "drugId" "diseaseId"
        ..$ clinical_indication_clinicalReportIds: chr [1:2] "clinical_indication_id" "clinicalReportIds"
       $ clinical_target         :List of 3
        ..$ clinical_target                  : chr [1:4] "id" "drugId" "targetId" "maxClinicalStage"
        ..$ clinical_target_diseases         : chr [1:3] "clinical_target_id" "diseaseFromSource" "diseaseId"
        ..$ clinical_target_clinicalReportIds: chr [1:2] "clinical_target_id" "clinicalReportIds"
       $ disease                 :List of 17
        ..$ disease                           : chr [1:8] "id" "code" "name" "description" ...
        ..$ disease_dbXRefs                   : chr [1:2] "disease_id" "dbXRefs"
        ..$ disease_parents                   : chr [1:2] "disease_id" "parents"
        ..$ disease_exactSynonyms             : chr [1:2] "disease_id" "exactSynonyms"
        ..$ disease_relatedSynonyms           : chr [1:2] "disease_id" "relatedSynonyms"
        ..$ disease_narrowSynonyms            : chr [1:2] "disease_id" "narrowSynonyms"
        ..$ disease_broadSynonyms             : chr [1:2] "disease_id" "broadSynonyms"
        ..$ disease_obsoleteTerms             : chr [1:2] "disease_id" "obsoleteTerms"
        ..$ disease_obsoleteXRefs             : chr [1:2] "disease_id" "obsoleteXRefs"
        ..$ disease_children                  : chr [1:2] "disease_id" "children"
        ..$ disease_ancestors                 : chr [1:2] "disease_id" "ancestors"
        ..$ disease_therapeuticAreas          : chr [1:2] "disease_id" "therapeuticAreas"
        ..$ disease_descendants               : chr [1:2] "disease_id" "descendants"
        ..$ disease_synonyms_hasExactSynonym  : chr [1:2] "disease_id" "synonyms_hasExactSynonym"
        ..$ disease_synonyms_hasRelatedSynonym: chr [1:2] "disease_id" "synonyms_hasRelatedSynonym"
        ..$ disease_synonyms_hasNarrowSynonym : chr [1:2] "disease_id" "synonyms_hasNarrowSynonym"
        ..$ disease_synonyms_hasBroadSynonym  : chr [1:2] "disease_id" "synonyms_hasBroadSynonym"
       $ drug_mechanism_of_action:List of 4
        ..$ drug_mechanism_of_action           : chr [1:6] "mechanismOfAction" "actionType" "targetName" "targetType" ...
        ..$ drug_mechanism_of_action_chemblIds : chr [1:2] "drug_mechanism_of_action_id" "chemblIds"
        ..$ drug_mechanism_of_action_references: chr [1:4] "drug_mechanism_of_action_id" "source" "ids" "urls"
        ..$ drug_mechanism_of_action_targets   : chr [1:2] "drug_mechanism_of_action_id" "targets"
       $ drug_molecule           :List of 5
        ..$ drug_molecule                : chr [1:9] "id" "canonicalSmiles" "inchiKey" "molblock" ...
        ..$ drug_molecule_synonyms       : chr [1:3] "drug_molecule_id" "label" "source"
        ..$ drug_molecule_tradeNames     : chr [1:3] "drug_molecule_id" "label" "source"
        ..$ drug_molecule_crossReferences: chr [1:3] "drug_molecule_id" "source" "ids"
        ..$ drug_molecule_childChemblIds : chr [1:2] "drug_molecule_id" "childChemblIds"
       $ drug_warning            :List of 3
        ..$ drug_warning           : chr [1:9] "toxicityClass" "country" "description" "id" ...
        ..$ drug_warning_chemblIds : chr [1:2] "drug_warning_id" "chemblIds"
        ..$ drug_warning_references: chr [1:4] "drug_warning_id" "id" "source" "url"
       $ go                      :List of 9
        ..$ go                    : chr [1:4] "id" "label" "namespace" "isObsolete"
        ..$ go_altIds             : chr [1:2] "go_id" "altIds"
        ..$ go_isA                : chr [1:2] "go_id" "isA"
        ..$ go_partOf             : chr [1:2] "go_id" "partOf"
        ..$ go_regulates          : chr [1:2] "go_id" "regulates"
        ..$ go_negativelyRegulates: chr [1:2] "go_id" "negativelyRegulates"
        ..$ go_positivelyRegulates: chr [1:2] "go_id" "positivelyRegulates"
        ..$ go_ancestors          : chr [1:2] "go_id" "ancestors"
        ..$ go_descendants        : chr [1:2] "go_id" "descendants"
       $ homology                :List of 1
        ..$ homology: chr [1:11] "targetId" "speciesId" "speciesName" "homologyType" ...
       $ pharmacovigilance       :List of 1
        ..$ pharmacovigilance: chr [1:7] "chembl_id" "event" "count" "llr" ...
       $ target                  :List of 16
        ..$ target                          : chr [1:9] "id" "approvedSymbol" "biotype" "genomicLocation_chromosome" ...
        ..$ target_go                       : chr [1:7] "target_id" "id" "source" "evidence" ...
        ..$ target_hallmarks_attributes     : chr [1:4] "target_id" "pmid" "description" "name"
        ..$ target_hallmarks_cancerHallmarks: chr [1:5] "target_id" "pmid" "description" "impact" ...
        ..$ target_synonyms                 : chr [1:3] "target_id" "label" "source"
        ..$ target_symbolSynonyms           : chr [1:3] "target_id" "label" "source"
        ..$ target_nameSynonyms             : chr [1:3] "target_id" "label" "source"
        ..$ target_functionDescriptions     : chr [1:2] "target_id" "functionDescriptions"
        ..$ target_subcellularLocations     : chr [1:6] "target_id" "location" "source" "termSL" ...
        ..$ target_targetClass              : chr [1:4] "target_id" "id" "label" "level"
        ..$ target_obsoleteSymbols          : chr [1:3] "target_id" "label" "source"
        ..$ target_obsoleteNames            : chr [1:3] "target_id" "label" "source"
        ..$ target_constraint               : chr [1:11] "target_id" "constraintType" "score" "exp" ...
        ..$ target_proteinIds               : chr [1:3] "target_id" "id" "source"
        ..$ target_dbXrefs                  : chr [1:3] "target_id" "id" "source"
        ..$ target_pathways                 : chr [1:4] "target_id" "pathwayId" "pathway" "topLevelTerm"
       $ target_safety_event     :List of 4
        ..$ target_safety_event           : chr [1:7] "targetId" "event" "eventId" "datasource" ...
        ..$ target_safety_event_effects   : chr [1:3] "target_safety_event_id" "direction" "dosing"
        ..$ target_safety_event_biosamples: chr [1:6] "target_safety_event_id" "tissueLabel" "tissueId" "cellLabel" ...
        ..$ target_safety_event_studies   : chr [1:4] "target_safety_event_id" "description" "name" "type"
       $ target_tractability     :List of 1
        ..$ target_tractability: chr [1:5] "targetId" "modality" "category" "value" ...
       $ transcript              :List of 8
        ..$ transcript                    : chr [1:10] "targetId" "transcriptId" "biotype" "proteinId" ...
        ..$ transcript_uniprotSwissprotIds: chr [1:2] "transcript_id" "uniprotSwissprotIds"
        ..$ transcript_uniprotTremblIds   : chr [1:2] "transcript_id" "uniprotTremblIds"
        ..$ transcript_uniprotIsoformIds  : chr [1:2] "transcript_id" "uniprotIsoformIds"
        ..$ transcript_alphafoldIds       : chr [1:2] "transcript_id" "alphafoldIds"
        ..$ transcript_dbXrefs            : chr [1:3] "transcript_id" "id" "source"
        ..$ transcript_flags              : chr [1:3] "transcript_id" "label" "value"
        ..$ transcript_exons              : chr [1:6] "transcript_id" "exonId" "chromosome" "start" ...

