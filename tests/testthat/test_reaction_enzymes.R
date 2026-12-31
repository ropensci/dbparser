context("Drug reaction enzymes are keyed to their drug and reaction")

library(dbparser)
library(testthat)

# Synthetic DrugBank-shaped XML, written for these tests only.
enzyme_xml <- function(id, uniprot) {
  paste0("<enzyme><drugbank-id>", id, "</drugbank-id>",
         "<name>Enzyme ", id, "</name>",
         "<uniprot-id>", uniprot, "</uniprot-id></enzyme>")
}

reaction_xml <- function(sequence, left, right, enzymes) {
  paste0("<reaction><sequence>", sequence, "</sequence>",
         "<left-element><drugbank-id>", left, "</drugbank-id>",
         "<name>", left, "</name></left-element>",
         "<right-element><drugbank-id>", right, "</drugbank-id>",
         "<name>", right, "</name></right-element>",
         if (nzchar(enzymes)) paste0("<enzymes>", enzymes, "</enzymes>")
         else "<enzymes/>",
         "</reaction>")
}

drug_xml <- function(id, reactions) {
  paste0('<drug type="small molecule" created="2020-01-01"',
         ' updated="2020-01-01">',
         '<drugbank-id primary="true">', id, "</drugbank-id>",
         "<name>Drug ", id, "</name>",
         "<reactions>", reactions, "</reactions></drug>")
}

drugbank_xml <- function(drugs) {
  paste0('<?xml version="1.0" encoding="UTF-8"?>',
         '<drugbank xmlns="http://www.drugbank.ca" version="5.1"',
         ' exported-on="2020-01-01">', drugs, "</drugbank>")
}

with_xml <- function(xml, parser) {
  doc <- XML::xmlParse(xml, asText = TRUE)
  old <- dbparser:::pkg_env$root
  on.exit(assign("root", old, envir = dbparser:::pkg_env), add = TRUE)
  assign("root", XML::xmlRoot(doc), envir = dbparser:::pkg_env)
  suppressMessages(parser())
}

cyp <- enzyme_xml("BE0002363", "P08684")
ugt <- enzyme_xml("BE0003693", "P22309")

xml <- drugbank_xml(paste0(
  drug_xml("DB99991", paste0(
    reaction_xml("1", "DB99991", "DBMET00001", cyp),
    reaction_xml("1", "DB99991", "DBMET00002", paste0(cyp, ugt)),
    reaction_xml("2", "DBMET00001", "DBMET00003", "")
  )),
  drug_xml("DB99992", reaction_xml("1", "DB99992", "DBMET00004", ugt))
))

reaction_key <- c("drugbank_id", "sequence", "left_drugbank_id",
                  "right_drugbank_id")

test_that("every enzyme row carries its drug and reaction keys", {
  enzymes   <- with_xml(xml, dbparser:::drug_reactions_enzymes)
  reactions <- with_xml(xml, dbparser:::drug_reactions)

  expect_equal(names(enzymes),
               c("enzyme_id", "name", "uniprot_id", "sequence",
                 "left_drugbank_id", "right_drugbank_id", "drugbank_id"))
  expect_equal(nrow(enzymes), 4)
  expect_equal(sort(table(enzymes$drugbank_id)),
               sort(table(c("DB99991", "DB99991", "DB99991", "DB99992"))))

  # the same enzyme in two reactions stays two distinct rows
  cyp_rows <- enzymes[enzymes$enzyme_id == "BE0002363", ]
  expect_setequal(cyp_rows$right_drugbank_id, c("DBMET00001", "DBMET00002"))

  # each enzyme row joins back to exactly one reaction
  joined <- merge(enzymes, reactions, by = reaction_key)
  expect_equal(nrow(joined), nrow(enzymes))
  expect_false(anyDuplicated(reactions[, reaction_key]) > 0)
})

test_that("reactions without enzymes give typed zero-row tables", {
  none <- drugbank_xml(drug_xml("DB99993",
                                reaction_xml("1", "DB99993", "DBMET00005",
                                             "")))
  enzymes <- with_xml(none, dbparser:::drug_reactions_enzymes)
  expect_equal(nrow(enzymes), 0)
  expect_true(all(reaction_key %in% names(enzymes)))
})

test_that("subset_drugbank_dvobject() keeps nested drug lists such as reactions", {
  dvobj <- dbparser:::init_dvobject()
  dvobj$drugs <- list(
    general_information = tibble::tibble(drugbank_id = c("DB99991",
                                                         "DB99992")),
    reactions = list(
      general_information = with_xml(xml, dbparser:::drug_reactions),
      reactions_enzymes   = with_xml(xml, dbparser:::drug_reactions_enzymes)
    )
  )

  one <- suppressMessages(subset_drugbank_dvobject(dvobj, "DB99992"))
  expect_equal(names(one$drugs$reactions),
               c("general_information", "reactions_enzymes"))
  expect_equal(unique(one$drugs$reactions$general_information$drugbank_id),
               "DB99992")
  expect_equal(one$drugs$reactions$reactions_enzymes$enzyme_id, "BE0003693")

  absent <- suppressMessages(subset_drugbank_dvobject(dvobj, "DB00000"))
  expect_null(absent$drugs$reactions)
})
