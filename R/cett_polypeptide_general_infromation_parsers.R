#' Collect every polypeptide of one CETT parent node
#'
#' Returns the `<polypeptide>` nodes of a target, enzyme, carrier or
#' transporter, whether they are direct children of the parent or sit inside
#' a `<polypeptides>` wrapper, in document order. A polypeptide whose `id`
#' repeats one already seen under the same parent is dropped. Unexpected
#' shapes raise a warning naming the drug and the parent.
#'
#' @param parent the target/ enzyme/ carrier/ transporter XML node
#' @param drugbank_id the DrugBank ID of the drug holding `parent`
#' @param parent_label singular CETT type, e.g. "target", used in warnings
#'
#' @return a list of polypeptide XML nodes, possibly empty
#' @keywords internal
#' @noRd
cett_polypeptide_nodes <- function(parent, drugbank_id, parent_label) {
  parent_id <- xmlValue(parent[["id"]])
  where     <- paste0("drug ", drugbank_id, ", ", parent_label, " ",
                      parent_id)
  children  <- xmlChildren(parent)
  nodes     <- children[names(children) == "polypeptide"]

  for (wrapper in children[names(children) == "polypeptides"]) {
    inner <- xmlChildren(wrapper)
    odd   <- setdiff(unique(names(inner)), c("polypeptide", "comment"))
    if (length(odd) > 0) {
      warning(paste0("Unexpected node(s) <", paste(odd, collapse = ">, <"),
                     "> inside <polypeptides> (", where, "); skipped."),
              call. = FALSE)
    }
    nodes <- c(nodes, inner[names(inner) == "polypeptide"])
  }

  ids <- vapply(nodes,
                function(p) {
                  id <- xmlGetAttr(p, name = "id")
                  if (is.null(id)) NA_character_ else id
                },
                character(1))
  if (anyNA(ids)) {
    warning(paste0("Polypeptide without an id attribute (", where,
                   "); its rows have NA polypeptide_id."),
            call. = FALSE)
  }
  duplicate <- !is.na(ids) & duplicated(ids)
  if (any(duplicate)) {
    warning(paste0("Polypeptide ", paste(unique(ids[duplicate]),
                                         collapse = ", "),
                   " repeated (", where, "); kept once."),
            call. = FALSE)
  }

  unname(nodes[!duplicate])
}

#' Singular CETT type and its ID column name
#'
#' @param cett_type "carriers", "enzymes", "targets" or "transporters"
#'
#' @return named character: `label` (e.g. "target") and `id_col`
#'  (e.g. "target_id")
#' @keywords internal
#' @noRd
cett_parent_names <- function(cett_type) {
  label <- substr(x = cett_type, start = 1, stop = nchar(cett_type) - 1)
  c(label = label, id_col = paste0(label, "_id"))
}

CETTPolyGeneralInfoParser <-
  R6::R6Class(
    "CETTPolyGeneralInfoParser",
    inherit = AbstractParser,
    private = list(
      parse_record = function() {
        cett_type <- strsplit(private$tibble_name, "_")[[1]][1]
        drugs <-  xmlChildren(pkg_env$root)
        pb <- progress_bar$new(total = xmlSize(drugs))
        polypeptides_tbl <-
          map_df(drugs,
                 ~ private$polypeptides_parser(., cett_type, pb)) %>% unique()
      },
      polypeptides_parser = function(rec, cett_type, pb) {
        pb$tick()
        drugbank_id  <- xmlValue(rec['drugbank-id'][[1]])
        parent_names <- cett_parent_names(cett_type)
        polypeptides <- map_df(xmlChildren(rec[[cett_type]]),
               ~ private$parent_rec(., drugbank_id, parent_names))
        if (NROW(polypeptides) > 0) {
          polypeptides$drugbank_id <- drugbank_id
        }
        polypeptides
      },
      parent_rec = function(r, drugbank_id, parent_names) {
        parent_id <- xmlValue(r[["id"]])
        p_table   <- map_df(
          cett_polypeptide_nodes(r, drugbank_id, parent_names[["label"]]),
          ~ private$polypeptide_rec(.)
        )
        if (NROW(p_table) > 0) {
          p_table[[parent_names[["id_col"]]]] <- parent_id
        }
        p_table
      },
      polypeptide_rec = function(p) {
        tibble(
          polypeptide_id = ifelse(is.null(xmlGetAttr(p, name = "id")), NA,
                                  xmlGetAttr(p, name = "id")),
          source = ifelse(is.null(xmlGetAttr(p,
                                             name = "source")), NA,
                          xmlGetAttr(p, name = "source")),
          name = xmlValue(p[["name"]]),
          general_function = xmlValue(p[["general-function"]]),
          specific_function = xmlValue(p[["specific-function"]]),
          gene_name = xmlValue(p[["gene-name"]]),
          locus = xmlValue(p[["locus"]]),
          cellular_location = xmlValue(p[["cellular-location"]]),
          transmembrane_regions = xmlValue(p[["transmembrane-regions"]]),
          signal_regions = xmlValue(p[["signal-regions"]]),
          theoretical_pi = xmlValue(p[["theoretical-pi"]]),
          molecular_weight = xmlValue(p[["molecular-weight"]]),
          chromosome_location = xmlValue(p[["chromosome-location"]]),
          organism = xmlValue(p[["organism"]]),
          organism_ncbi_taxonomy_id = xmlGetAttr(p[["organism"]],
                                                 name = "ncbi-taxonomy-id"),
          amino_acid_sequence = xmlValue(p[["amino-acid-sequence"]]),
          amino_acid_format = xmlGetAttr(p[["amino-acid-sequence"]],
                                         name = "format"),
          gene_sequence = xmlValue(p[["gene-sequence"]]),
          gene_format = xmlGetAttr(p[["gene-sequence"]],
                                   name = "format")
        )
      }
    )
  )

#' Carriers/ Enzymes/ Targets/ Transporters Polypeptide parsers
#'
#' Extract descriptions of identified polypeptide targets, enzymes, carriers,
#'  or transporters. Every polypeptide of a parent is returned, whether it is
#'  a direct child or inside a `<polypeptides>` wrapper; a row is keyed by
#'  `polypeptide_id` together with the parent ID.
#'
#'
#' @return a tibble with 21 variables:
#' \describe{
#'   \item{polypeptide_id}{\href{https://www.uniprot.org/}{Universal Protein Resource
#'   (UniProt) identifier}}
#'   \item{source}{Specifies whether the identified polypeptide ID is
#'   associated with any of the following UniProt knowledge bases:
#'   Swiss-Prot, which is manually annotated and reviewed, or TrEMBL,
#'   which is automatically annotated and not reviewed.}
#'   \item{name}{}
#'   \item{general_function}{General summary of the physiological function of
#'   the polypeptide}
#'   \item{specific_function}{A more specific description of the polypeptide’s
#'    physiological function within the cell.}
#'   \item{gene_name}{The short name commonly associated with the associated
#'    gene. Eg. PTGS1.}
#'   \item{locus}{The specific chromosomal location or position of the gene’s
#'    sequence on a chromosome.}
#'   \item{cellular_location}{The cellular location of the polypeptide.}
#'   \item{transmembrane_regions}{Areas of the polypeptide sequence that span
#'    a biological membrane.}
#'   \item{signal_regions}{Location of any signal peptides within the
#'    polypeptide sequence.}
#'   \item{theoretical_pi}{Theoretical isoelectric point.}
#'   \item{molecular_weight}{The molecular weight of the polypeptide.}
#'   \item{chromosome_location}{The chromosomal location of the polypeptide
#'   gene}
#'   \item{organism}{The organism in which this polypeptide functions.}
#'   \item{organism_ncbi_taxonomy_id}{}
#'   \item{amino_acid_sequence}{The amino acid sequence of the polypeptide}
#'   \item{amino_acid_format}{}
#'   \item{gene_sequence}{The sequence of the associated gene.}
#'   \item{gene_format}{}
#'   \item{carrier_id/ enzyme_id/ target_id/ transporter_id}{ID of the
#'   parent carrier, enzyme, target or transporter}
#'   \item{drugbank_id}{drugbank id}
#' }
#' @keywords internal
#' @name cett_poly_doc
NULL

#' @rdname cett_poly_doc
carriers_polypeptides <- function() {
  CETTPolyGeneralInfoParser$new(
    "carriers_polypeptides"
  )$parse()
}

#' @rdname cett_poly_doc
enzymes_polypeptides <- function() {
  CETTPolyGeneralInfoParser$new(
    "enzymes_polypeptides"
  )$parse()
}

#' @rdname cett_poly_doc
targets_polypeptides <- function() {
  CETTPolyGeneralInfoParser$new(
    "targets_polypeptides"
  )$parse()
}

#' @rdname cett_poly_doc
transporters_polypeptides <- function() {
  CETTPolyGeneralInfoParser$new(
    "transporters_polypeptides"
  )$parse()
}
