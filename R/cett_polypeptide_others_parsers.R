CETTPolyOtherParser <-
  R6::R6Class(
    "CETTPolyOtherParser",
    inherit = AbstractParser,
    private = list(
      parse_record = function() {
        drugs        <- xmlChildren(pkg_env$root)
        pb           <- progress_bar$new(total = xmlSize(drugs))
        cett_type    <- strsplit(private$tibble_name, "_")[[1]][1]
        parent_names <- cett_parent_names(cett_type)

        map_df(drugs, ~ private$org(., cett_type, parent_names, pb)) %>%
          unique()
      },
      org = function(rec, cett_type, parent_names, pb) {
        pb$tick()
        drugbank_id <- xmlValue(rec['drugbank-id'][[1]])
        map_df(
          xmlChildren(rec[[cett_type]]),
          ~ private$parent_rec(., drugbank_id, parent_names)
        )
      },
      parent_rec = function(r, drugbank_id, parent_names) {
        parent_id <- xmlValue(r[["id"]])
        parsed    <- map_df(
          cett_polypeptide_nodes(r, drugbank_id, parent_names[["label"]]),
          ~ private$polypeptide_rec(.)
        )
        if (NROW(parsed) > 0) {
          parsed[[parent_names[["id_col"]]]] <- parent_id
        }
        parsed
      },
      polypeptide_rec = function(p) {
        parsed <- NULL
        node   <- p[[private$object_node]]
        if (!is.null(node) && (xmlSize(node) > 0)) {
          parsed <- xmlToDataFrame(node, stringsAsFactors = FALSE)
          if (NROW(parsed) > 0) {
            polypeptide_id        <- xmlGetAttr(p, name = "id")
            parsed$polypeptide_id <- if (is.null(polypeptide_id)) {
              NA_character_
            } else {
              polypeptide_id
            }
          } else {
            parsed <- NULL
          }
        }
        parsed
      }
    )
  )

#' Rename the synonym column of a CETT polypeptide synonyms table
#'
#' `xmlToDataFrame()` names the synonym text column `text`.
#'
#' @param syn the parsed synonyms tibble
#'
#' @return `syn` with `text` renamed to `synonym`
#' @keywords internal
#' @noRd
rename_polypeptide_synonym <- function(syn) {
  if ("text" %in% names(syn)) {
    names(syn)[names(syn) == "text"] <- "synonym"
  }
  syn
}

#' Carriers/ Enzymes/ Targets/ Transporters Polypeptide PFAMS parsers
#'
#' Extract descriptions of identified polypeptide PFAMS targets, enzymes,
#'  carriers, or transporters.
#'
#'
#' @return a tibble with 4 variables:
#' \describe{
#'   \item{name}{The sequence of the associated gene.}
#'   \item{identifier}{}
#'   \item{polypeptide_id}{polypeptide id}
#'   \item{carrier_id/ enzyme_id/ target_id/ transporter_id}{ID of the
#'   parent carrier, enzyme, target or transporter}
#' }
#' @keywords internal
#' @name cett_poly_pfms_doc
NULL

#' Carriers/ Enzymes/ Targets/ Transporters Polypeptide External Identifiers
#' parsers
#'
#' Extract descriptions of identified polypeptide external identifiers for
#' targets, enzymes, carriers, or transporters.
#'
#'
#' @return a tibble with 4 variables:
#' \describe{
#'   \item{resource}{Name of the source database.}
#'   \item{identifier}{Identifier for this drug in the given resource.}
#'   \item{polypeptide_id}{polypeptide id}
#'   \item{carrier_id/ enzyme_id/ target_id/ transporter_id}{ID of the
#'   parent carrier, enzyme, target or transporter}
#' }
#' @keywords internal
#' @name cett_ex_identity_doc
NULL

#' Carriers/ Enzymes/ Targets/ Transporters Polypeptide GO Classifier
#' parsers
#'
#' Extract descriptions of identified polypeptide go classifier for targets,
#'  enzymes, carriers, or transporters.
#'
#'
#' @return a tibble with 4 variables:
#' \describe{
#'   \item{category}{}
#'   \item{description}{}
#'   \item{polypeptide_id}{polypeptide id}
#'   \item{carrier_id/ enzyme_id/ target_id/ transporter_id}{ID of the
#'   parent carrier, enzyme, target or transporter}
#' }
#' @keywords internal
#' @name cett_go_doc
NULL

#' Carriers/ Enzymes/ Targets/ Transporters Polypeptide Synonyms parsers
#'
#' Extract descriptions of identified polypeptide synonyms for targets,
#'  enzymes, carriers, or transporters.
#'
#'
#' @return a tibble with 3 variables:
#' \describe{
#'   \item{synonym}{}
#'   \item{polypeptide_id}{polypeptide id}
#'   \item{carrier_id/ enzyme_id/ target_id/ transporter_id}{ID of the
#'   parent carrier, enzyme, target or transporter}
#' }
#' @keywords internal
#' @name cett_poly_syn_doc
NULL

#' @rdname cett_poly_pfms_doc
carriers_polypeptides_pfams <- function() {
    CETTPolyOtherParser$new(
      "carriers_polypeptides_pfams",
      "pfams"
    )$parse()
  }

#' @rdname cett_poly_pfms_doc
enzymes_polypeptides_pfams <- function() {
    CETTPolyOtherParser$new(
      "enzymes_polypeptides_pfams",
      "pfams"
    )$parse()
  }

#' @rdname cett_poly_pfms_doc
targets_polypeptides_pfams <- function() {
    CETTPolyOtherParser$new(
      "targets_polypeptides_pfams",
      "pfams"
    )$parse()
  }

#' @rdname cett_poly_pfms_doc
transporters_polypeptides_pfams <- function() {
    CETTPolyOtherParser$new(
      "transporters_polypeptides_pfams",
      "pfams"
    )$parse()
  }

#' @rdname cett_ex_identity_doc
carriers_polypep_ex_ident <-
  function() {
    CETTPolyOtherParser$new(
      "carriers_polypeptides_ext_id",
      "external-identifiers"
    )$parse()
  }

#' @rdname cett_ex_identity_doc
enzymes_polypep_ex_ident <- function() {
    CETTPolyOtherParser$new(
      "enzymes_polypeptides_ext_id",
      "external-identifiers"
    )$parse()
  }

#' @rdname cett_ex_identity_doc
targets_polypep_ex_ident <- function() {
    CETTPolyOtherParser$new(
      "targets_polypeptides_ext_id",
      "external-identifiers"
    )$parse()
  }

#' @rdname cett_ex_identity_doc
transporters_polypep_ex_ident <- function() {
    CETTPolyOtherParser$new(
      "transporters_polypeptides_ext_id",
      "external-identifiers"
    )$parse()
  }

#' @rdname cett_go_doc
carriers_polypeptides_go <- function() {
    CETTPolyOtherParser$new(
      "carriers_polypeptides_go",
      "go-classifiers"
    )$parse()
  }

#' @rdname cett_go_doc
enzymes_polypeptides_go <- function() {
    CETTPolyOtherParser$new(
      "enzymes_polypeptides_go",
      "go-classifiers"
    )$parse()
  }

#' @rdname cett_go_doc
targets_polypeptides_go <- function() {
    CETTPolyOtherParser$new(
      "targets_polypeptides_go",
      "go-classifiers"
    )$parse()
  }

#' @rdname cett_go_doc
transporters_polypeptides_go <- function() {
    CETTPolyOtherParser$new(
      "transporters_polypeptides_go",
      "go-classifiers"
    )$parse()
  }

#' @rdname cett_poly_syn_doc
carriers_polypeptides_syn <- function() {
    syn <- CETTPolyOtherParser$new(
      "carriers_polypeptides_syn",
      "synonyms"
    )$parse()

    rename_polypeptide_synonym(syn)
  }

#' @rdname cett_poly_syn_doc
enzymes_polypeptides_syn <- function() {
    syn <- CETTPolyOtherParser$new(
      "enzymes_polypeptides_syn",
      "synonyms"
    )$parse()

    rename_polypeptide_synonym(syn)
  }

#' @rdname cett_poly_syn_doc
targets_polypeptides_syn <- function() {
    syn <- CETTPolyOtherParser$new(
      "targets_polypeptides_syn",
      "synonyms"
    )$parse()

    rename_polypeptide_synonym(syn)
  }

#' @rdname cett_poly_syn_doc
transporters_polypeptides_syn <- function() {
    syn <- CETTPolyOtherParser$new(
      "transporters_polypeptides_syn",
      "synonyms"
    )$parse()

    rename_polypeptide_synonym(syn)
  }
