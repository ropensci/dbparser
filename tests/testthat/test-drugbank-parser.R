context("test parse drug all nodes")

library(dbparser)
library(testthat)
library(XML)
library(tibble)
library(purrr)

classlist <- function(x) {
  map_df(x, class)
}

test_that(
  desc = "Read database incorrectly",
  code = {
    expect_null(read_drugbank_xml_db("I_do_not_exist_file.xml"))
    expect_null(read_drugbank_xml_db("drugbank_record"))
  }
)

biotech  <- "drugbank_record_biotech.xml"
q_parser <- purrr::quietly(parseDrugBank)

test_that(
  desc = "parse DrugBank DB - default params",
  code = {
    local_edition(3)
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"))
    # metadata holds file hashes and the package version; tested in
    # test_source_metadata.R, kept out of the snapshot
    attr(dvobj$result, "source_metadata") <- NULL
    expect_snapshot(dvobj$result)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      drug_options = NULL)
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      drug_options = NA)
    expect_equal(length(dvobj$result), 1)
  }
)


test_that(
  desc = "parse DrugBank DB - invalid options",
  code = {
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      drug_options = c("a", "b"))
    expect_true(grepl("Options: ' a, b ' are invalid, setting 'drug_options' to default value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    ######## ref options
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      references_options = c("a", "b"))
    expect_true(grepl("Options: ' a, b ' are invalid, setting 'references_options' to default value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    ####### cett options
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      cett_options = c("a", "b"))
    expect_true(grepl("Options: ' a, b ' are invalid, setting 'cett_options' to default value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    ####### parse_products options
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = NULL)
    expect_true(grepl("'parse_products' must have single logical value", dvobj$messages[1]))

    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = NA)
    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = c("a", "b"))
    expect_equal(length(dvobj$result), 1)

    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = c(1, 3))
    expect_equal(length(dvobj$result), 1)

    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = "c")
    expect_equal(length(dvobj$result), 1)

    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = 1)
    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    ####### parse_products options
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = NULL)
    expect_true(grepl("'parse_products' must have single logical value", dvobj$messages[1]))

    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = NA)
    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = c("a", "b"))
    expect_equal(length(dvobj$result), 1)

    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = c(1, 3))
    expect_equal(length(dvobj$result), 1)

    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = "c")
    expect_equal(length(dvobj$result), 1)

    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_products = 1)
    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[1]))
    expect_equal(length(dvobj$result), 1)

    #test all invalid
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      drug_options       = c("a", "b"),
                      references_options = c("a", "b"),
                      cett_options       = c("a", "b"),
                      parse_salts        = 2,
                      parse_products     = c("a", "b"))
    expect_true(grepl("Options: ' a, b ' are invalid",
                      dvobj$messages[1]))
    expect_true(grepl("Options: ' a, b ' are invalid",
                      dvobj$messages[2]))
    expect_true(grepl("Options: ' a, b ' are invalid",
                      dvobj$messages[3]))
    expect_true(grepl("'parse_salts' must have single logical value",
                      dvobj$messages[4]))
    expect_true(grepl("'parse_products' must have single logical value",
                      dvobj$messages[5]))

    expect_equal(length(dvobj$result), 1)
  }
)


test_that(
  desc = "parse DrugBank DB - drug_node_options",
  code = {
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      drug_options = c("atc_codes", "patents"))
    expect_equal(length(dvobj$result$drugs), 3)
    expect_equal(names(dvobj$result$drugs),
                 c("general_information", "atc_codes", "patents"))
    expect_equal(dim(dvobj$result$drugs$atc_codes), c(1, 10))
    expect_equal(dim(dvobj$result$drugs$patents), c(1, 6))
  }
)


test_that(
  desc = "parse DrugBank DB - references_node_options",
  code = {
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      references_options = c("carrier_books", "transporter_books"))
    expect_equal(length(dvobj$result$references), 2)
    expect_equal(names(dvobj$result$references),
                 c("carriers", "transporters"))
    expect_equal(dim(dvobj$result$references$carriers$books), c(0, 4))
    expect_equal(names(dvobj$result$references$carriers$books),
                 c("ref_id", "isbn", "citation", "carrier_id"))
    expect_equal(dim(dvobj$result$references$transporters$books), c(0, 4))
    expect_equal(names(dvobj$result$references$transporters$books),
                 c("ref_id", "isbn", "citation", "transporter_id"))
  }
)


test_that(
  desc = "parse DrugBank DB - cett_nodes_options",
  code = {
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      cett_options = c("targets"))
    expect_equal(length(dvobj$result$cett), 1)
    expect_equal(names(dvobj$result$cett),
                 c("targets"))
    expect_equal(dim(dvobj$result$cett$targets$general_information), c(1, 6))
    expect_equal(dim(dvobj$result$cett$targets$actions), c(1, 3))
  }
)

test_that(
  desc = "parse DrugBank DB - polypeptide chromosome_location is parsed",
  code = {
    dvobj <- q_parser(system.file("extdata",
                                  "drugbank_record_small_molecule.xml",
                                  package = "dbparser"),
                      cett_options = c("targets", "enzymes"))
    target_poly <- dvobj$result$cett$targets$polypeptides$general_information
    enzyme_poly <- dvobj$result$cett$enzymes$polypeptides$general_information
    expect_equal(target_poly$chromosome_location, "11")
    expect_equal(enzyme_poly$chromosome_location, "17")
  }
)


test_that(
  desc = "parse DrugBank DB - absent nodes give typed zero-row tibbles",
  code = {
    # drugbank_record.xml has no salts, SNP effects or carriers
    dvobj <- q_parser(system.file("extdata",
                                  "drugbank_record.xml",
                                  package = "dbparser"),
                      drug_options = c("snp_effects", "ahfs_codes"),
                      parse_salts  = TRUE,
                      cett_options = c("carriers"))
    salts <- dvobj$result$salts
    expect_s3_class(salts, "tbl_df")
    expect_equal(nrow(salts), 0)
    expect_equal(names(salts),
                 c("db_salt_id", "name", "unii", "cas_number", "inchikey",
                   "average_mass", "monoisotopic_mass", "smiles", "inchi",
                   "formula", "drugbank_id"))
    expect_true(all(vapply(salts, is.character, logical(1))))

    expect_equal(dim(dvobj$result$drugs$snp_effects), c(0, 9))
    expect_equal(names(dvobj$result$drugs$ahfs_codes),
                 c("ahfs_code", "drugbank_id"))

    carriers <- dvobj$result$cett$carriers
    expect_equal(names(carriers$general_information),
                 c("carrier_id", "name", "organism", "known_action",
                   "position", "drugbank_id"))
    expect_equal(nrow(carriers$general_information), 0)
    expect_equal(names(carriers$actions),
                 c("action", "carrier_id", "drugbank_id"))
    expect_equal(names(carriers$polypeptides$synonyms),
                 c("synonym", "polypeptide_id", "carrier_id"))
    expect_equal(ncol(carriers$polypeptides$general_information), 21)
  }
)


test_that(
  desc = "parse DrugBank DB - no table is 0 x 0, columns match the registry",
  code = {
    tables <- function(x, path = "") {
      if (is.data.frame(x)) {
        return(stats::setNames(list(x), path))
      }
      unlist(lapply(names(x), function(n) tables(x[[n]], paste0(path, "$", n))),
             recursive = FALSE)
    }
    parsed <- list()
    for (record in c("drugbank_record.xml", "drugbank_record_biotech.xml",
                     "drugbank_record_small_molecule.xml")) {
      dvobj <- q_parser(system.file("extdata", record, package = "dbparser"),
                        drug_options       = drug_node_options(),
                        parse_salts        = TRUE,
                        parse_products     = TRUE,
                        references_options = references_node_options(),
                        cett_options       = cett_nodes_options())$result
      parsed[[record]] <- tables(unclass(dvobj))
      for (tbl in parsed[[record]]) {
        expect_s3_class(tbl, "tbl_df")
        expect_gt(ncol(tbl), 0)
      }
    }
    # a table empty in one record and filled in another: the filled table's
    # columns are among the empty table's registered columns
    paths   <- unique(unlist(lapply(parsed, names)))
    checked <- 0
    for (path in paths) {
      found  <- Filter(Negate(is.null), lapply(parsed, `[[`, path))
      empty  <- Filter(function(t) nrow(t) == 0, found)
      filled <- Filter(function(t) nrow(t) > 0, found)
      if (length(empty) > 0 && length(filled) > 0) {
        for (tbl in filled) {
          expect_true(all(names(tbl) %in% names(empty[[1]])), info = path)
        }
        checked <- checked + 1
      }
    }
    expect_gt(checked, 10)
  }
)


test_that(
  desc = "DrugBank tables match their registered columns",
  code = {
    columns <- drugbank_table_columns()
    expect_false(anyDuplicated(names(columns)) > 0)
    for (name in names(columns)) {
      empty <- empty_drugbank_table(name)
      expect_equal(names(empty), columns[[name]])
      expect_equal(nrow(empty), 0)
    }
    expect_null(empty_drugbank_table("not_a_table"))

    # each node parser, on a record whose nodes are all emptied and on the
    # sample records: never 0 x 0, and filled columns are within the empty ones
    src     <- unlist(lapply(list(parse_drug_nodes, parse_references_node,
                                   parse_cett_node),
                              function(f) deparse(body(f))))
    parsers <- regmatches(src, regexpr("(?<=\\]\\] <- )\\w+(?=\\(\\)$)", src,
                                       perl = TRUE))
    parsers <- setdiff(c(parsers, "drug_salts", "drug_products"),
                       c("drug_general_information", "drug_pharmacology",
                         "drug_classification"))
    expect_gt(length(parsers), 70)

    record  <- system.file("extdata", "drugbank_record.xml",
                           package = "dbparser")
    emptied <- XML::xmlRoot(XML::xmlParse(record))
    for (drug in XML::xmlChildren(emptied)) {
      for (node in XML::xmlChildren(drug)) {
        if (!XML::xmlName(node) %in% c("drugbank-id", "name")) {
          XML::removeChildren(node, kids = XML::xmlChildren(node))
        }
      }
    }
    old_root <- pkg_env$root
    on.exit(pkg_env$root <- old_root, add = TRUE)
    samples  <- c("drugbank_record.xml", "drugbank_record_biotech.xml",
                  "drugbank_record_small_molecule.xml")
    for (parser in parsers) {
      pkg_env$root <- emptied
      empty <- suppressMessages(get(parser)())
      expect_s3_class(empty, "tbl_df")
      expect_equal(nrow(empty), 0, info = parser)
      expect_gt(ncol(empty), 0)
      for (sample in samples) {
        pkg_env$root <- XML::xmlRoot(suppressMessages(read_drugbank_xml_db(
          system.file("extdata", sample, package = "dbparser"))))
        filled <- suppressMessages(get(parser)())
        expect_true(all(names(filled) %in% names(empty)),
                    info = paste(parser, sample))
      }
    }
  }
)


test_that(
  desc = "parse DrugBank DB - boolean params",
  code = {
    dvobj <- q_parser(system.file("extdata",
                                  biotech,
                                  package = "dbparser"),
                      parse_salts    = FALSE,
                      parse_products = FALSE)
    expect_equal(length(dvobj$result), 1)
    expect_equal(names(dvobj$result), "drugs")
  }
)


test_that(
  desc = "parse DrugBank DB - small molecule",
  code = {
    local_edition(3)
    small_molecule <- "drugbank_record_small_molecule.xml"
    dvobj          <- q_parser(system.file("extdata",
                                           small_molecule,
                                           package = "dbparser"),
                               drug_options       = drug_node_options(),
                               parse_salts        = TRUE,
                               parse_products     = TRUE,
                               references_options = references_node_options(),
                               cett_options       = cett_nodes_options())
    # metadata holds file hashes and the package version; tested in
    # test_source_metadata.R, kept out of the snapshot
    attr(dvobj$result, "source_metadata") <- NULL
    expect_snapshot(dvobj$result)
  }
)


test_that(
  desc = "parse DrugBank DB - zip file",
  code = {
    local_edition(3)
    small_molecule <- "drugbank_record.zip"
    dvobj          <- q_parser(system.file("extdata",
                                           small_molecule,
                                           package = "dbparser"))
    # metadata holds file hashes and the package version; tested in
    # test_source_metadata.R, kept out of the snapshot
    attr(dvobj$result, "source_metadata") <- NULL
    expect_snapshot(dvobj$result)
  }
)

test_that(
  desc = "parse DrugBank DB - zip file leaves package and input folders unchanged",
  code = {
    folder_state <- function(path) {
      files <- list.files(path, recursive = TRUE, all.files = TRUE,
                          no.. = TRUE, full.names = TRUE)
      tools::md5sum(sort(files))
    }

    pkg_dir    <- system.file(package = "dbparser")
    pkg_before <- folder_state(pkg_dir)
    dvobj      <- q_parser(system.file("extdata",
                                       "drugbank_record.zip",
                                       package = "dbparser"))
    expect_s3_class(dvobj$result, "dvobject")
    expect_identical(folder_state(pkg_dir), pkg_before)

    input_dir <- tempfile("dbparser_input_")
    dir.create(input_dir)
    on.exit(unlink(input_dir, recursive = TRUE), add = TRUE)
    file.copy(system.file("extdata", "drugbank_record.zip",
                          package = "dbparser"),
              input_dir)
    dvobj <- q_parser(file.path(input_dir, "drugbank_record.zip"))
    expect_s3_class(dvobj$result, "dvobject")
    expect_identical(list.files(input_dir, all.files = TRUE, no.. = TRUE),
                     "drugbank_record.zip")
  }
)
