context("CETT polypeptides: every polypeptide of a parent is read (#188)")

library(dbparser)
library(testthat)

# Synthetic DrugBank-shaped XML, written for these tests only.
polypeptide_xml <- function(id, gene) {
  paste0(
    '<polypeptide id="', id, '" source="Swiss-Prot">',
    "<name>Protein ", gene, "</name>",
    "<gene-name>", gene, "</gene-name>",
    '<organism ncbi-taxonomy-id="9606">Humans</organism>',
    "<external-identifiers><external-identifier>",
    "<resource>HUGO Gene Nomenclature Committee (HGNC)</resource>",
    "<identifier>HGNC:", gene, "</identifier>",
    "</external-identifier></external-identifiers>",
    "<synonyms><synonym>", gene, " alias</synonym></synonyms>",
    "<pfams><pfam><identifier>PF", gene, "</identifier>",
    "<name>Domain ", gene, "</name></pfam></pfams>",
    "<go-classifiers><go-classifier><category>component</category>",
    "<description>membrane ", gene, "</description>",
    "</go-classifier></go-classifiers>",
    '<amino-acid-sequence format="FASTA">&gt;', gene, " MKT</amino-acid-sequence>",
    '<gene-sequence format="FASTA">&gt;', gene, " ATG</gene-sequence>",
    "</polypeptide>"
  )
}

target_xml <- function(id, body) {
  paste0('<target position="1"><id>', id, "</id><name>Target ", id,
         "</name><organism>Humans</organism>", body, "</target>")
}

drugbank_xml <- function(targets) {
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<drugbank xmlns="http://www.drugbank.ca" version="5.1"',
    ' exported-on="2020-01-01">',
    '<drug type="small molecule" created="2020-01-01" updated="2020-01-01">',
    '<drugbank-id primary="true">DB99999</drugbank-id>',
    "<name>Synthetic drug</name>",
    "<targets>", targets, "</targets>",
    "</drug></drugbank>"
  )
}

# Load `xml` the way parseDrugBank() does and run one internal parser.
with_xml <- function(xml, parser) {
  doc <- XML::xmlParse(xml, asText = TRUE)
  old <- dbparser:::pkg_env$root
  on.exit(assign("root", old, envir = dbparser:::pkg_env), add = TRUE)
  assign("root", XML::xmlRoot(doc), envir = dbparser:::pkg_env)
  parser()
}

all_tables <- function(xml) {
  list(
    general  = with_xml(xml, dbparser:::targets_polypeptides),
    ext_id   = with_xml(xml, dbparser:::targets_polypep_ex_ident),
    synonyms = with_xml(xml, dbparser:::targets_polypeptides_syn),
    pfams    = with_xml(xml, dbparser:::targets_polypeptides_pfams),
    go       = with_xml(xml, dbparser:::targets_polypeptides_go)
  )
}

expect_keys <- function(tables, expected) {
  # expected: data frame of polypeptide_id + target_id pairs
  expected <- expected[order(expected$polypeptide_id), , drop = FALSE]
  for (name in names(tables)) {
    tbl  <- tables[[name]]
    expect_true(all(c("polypeptide_id", "target_id") %in% names(tbl)),
                info = name)
    keys <- unique(as.data.frame(tbl[, c("polypeptide_id", "target_id")]))
    keys <- keys[order(keys$polypeptide_id), , drop = FALSE]
    rownames(keys) <- NULL
    rownames(expected) <- NULL
    expect_equal(keys, expected, info = name)
  }
}

two_children <- function(first, second) {
  drugbank_xml(target_xml("BE0000001",
                          paste0(polypeptide_xml(first[1], first[2]),
                                 polypeptide_xml(second[1], second[2]))))
}

p1 <- c("P00001", "AAA1")
p2 <- c("P00002", "BBB2")
pair <- data.frame(polypeptide_id = c("P00001", "P00002"),
                   target_id      = "BE0000001",
                   stringsAsFactors = FALSE)

test_that("a target with two direct polypeptides returns both, in any order", {
  ab <- suppressMessages(all_tables(two_children(p1, p2)))
  ba <- suppressMessages(all_tables(two_children(p2, p1)))
  expect_keys(ab, pair)
  expect_keys(ba, pair)
  expect_equal(nrow(ab$general), 2)
  expect_setequal(ab$general$gene_name, c("AAA1", "BBB2"))
  expect_setequal(ba$general$gene_name, c("AAA1", "BBB2"))
  expect_equal(ab$general$drugbank_id, c("DB99999", "DB99999"))
  expect_setequal(ab$synonyms$synonym, c("AAA1 alias", "BBB2 alias"))
  expect_setequal(ab$pfams$identifier, c("PFAAA1", "PFBBB2"))
  expect_equal(names(ab$synonyms), c("synonym", "polypeptide_id", "target_id"))
  expect_equal(names(ab$ext_id),
               c("resource", "identifier", "polypeptide_id", "target_id"))
})

test_that("two targets each keep their own polypeptides", {
  xml <- drugbank_xml(paste0(
    target_xml("BE0000001", paste0(polypeptide_xml("P00001", "AAA1"),
                                   polypeptide_xml("P00002", "BBB2"))),
    target_xml("BE0000002", polypeptide_xml("P00003", "CCC3"))
  ))
  tables <- suppressMessages(all_tables(xml))
  expect_keys(tables,
              data.frame(polypeptide_id = c("P00001", "P00002", "P00003"),
                         target_id      = c("BE0000001", "BE0000001",
                                            "BE0000002"),
                         stringsAsFactors = FALSE))
})

test_that("polypeptides inside a <polypeptides> wrapper are read", {
  xml <- drugbank_xml(target_xml(
    "BE0000001",
    paste0("<polypeptides>", polypeptide_xml("P00001", "AAA1"),
           polypeptide_xml("P00002", "BBB2"), "</polypeptides>")
  ))
  tables <- suppressMessages(all_tables(xml))
  expect_keys(tables, pair)
})

test_that("unexpected shapes warn, naming the drug and the target", {
  odd <- drugbank_xml(target_xml(
    "BE0000001",
    paste0(polypeptide_xml("P00001", "AAA1"),
           polypeptide_xml("P00001", "AAA1"),
           "<polypeptides><note>x</note></polypeptides>")
  ))
  warnings <- character()
  gi <- withCallingHandlers(
    suppressMessages(with_xml(odd, dbparser:::targets_polypeptides)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_length(warnings, 2)
  expect_true(any(grepl(
    "<note> inside <polypeptides> (drug DB99999, target BE0000001)",
    warnings, fixed = TRUE)))
  expect_true(any(grepl(
    "P00001 repeated (drug DB99999, target BE0000001)",
    warnings, fixed = TRUE)))
  expect_equal(gi$polypeptide_id, "P00001")

  no_id <- drugbank_xml(target_xml(
    "BE0000001",
    sub(' id="P00001"', "", polypeptide_xml("P00001", "AAA1"))
  ))
  expect_warning(
    gi <- suppressMessages(with_xml(no_id, dbparser:::targets_polypeptides)),
    "without an id attribute \\(drug DB99999, target BE0000001\\)")
  expect_true(is.na(gi$polypeptide_id))
})

test_that("a target without polypeptides gives typed zero-row tables", {
  xml    <- drugbank_xml(target_xml("BE0000001", ""))
  tables <- suppressMessages(all_tables(xml))
  for (name in names(tables)) {
    expect_equal(nrow(tables[[name]]), 0, info = name)
    expect_true("polypeptide_id" %in% names(tables[[name]]), info = name)
  }
})
