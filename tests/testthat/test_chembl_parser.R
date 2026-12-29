# parseChEMBL(): input checks with no source data, and the parser on
# dbparser.data's ChEMBL 37 sample (eleven molecules and their partners).

test_that("missing Suggests packages give a clear error", {
  skip_if(requireNamespace("DBI", quietly = TRUE) && requireNamespace("RSQLite", quietly = TRUE),
          "DBI and RSQLite are installed")
  expect_error(parseChEMBL("x.db"), "ChEMBL support needs")
})

test_that("parseChEMBL() checks its input", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  expect_error(parseChEMBL(file.path(tempdir(), "no_such.db")), "not found")

  not_chembl <- tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), not_chembl)
  DBI::dbWriteTable(con, "molecule_dictionary", data.frame(molregno = 1L))
  DBI::dbDisconnect(con)
  on.exit(unlink(not_chembl))
  expect_error(parseChEMBL(not_chembl), "tables missing: molecule_hierarchy")
})

test_that("warning countries are split into one row per country", {
  warnings <- tibble::tibble(warning_id = 1:3, molregno = c(10L, 10L, 11L),
                             warning_type = "Withdrawn", warning_year = c(2001L, NA, 1990L),
                             warning_country = c("Germany; United States", NA, "France"))
  countries <- split_warning_countries(warnings)
  expect_identical(countries$country, c("Germany", "United States", "France"))
  expect_identical(countries$warning_id, c(1L, 1L, 3L))
})

chembl_sample <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("dbparser.data")
  suppressMessages(parseChEMBL(
    dbparser.data::dbparser_data_path("chembl", "chembl_37_sample.db"),
    retrieved_at = "2026-12-28"))
}

molregno_of <- function(chembl, chembl_id) {
  chembl$molecule_dictionary$molregno[chembl$molecule_dictionary$chembl_id == chembl_id]
}

test_that("the chembl_37 sample parses into the documented tables and columns", {
  testthat::local_edition(3)
  chembl <- chembl_sample()
  expect_s3_class(chembl, "dvobject")
  expect_named(chembl, c(names(chembl_tables()), "drug_warning_country"), ignore.order = TRUE)
  expect_false("molfile" %in% names(chembl$compound_structures))
  expect_false("sequence" %in% names(chembl$component_sequences))
  expect_snapshot(for (table in sort(names(chembl))) {
    cat(table, ": ", paste(names(chembl[[table]]), collapse = ", "), "\n", sep = "")
  })
})

test_that("trade names stay on the molecule ChEMBL gives them (no inheritance)", {
  chembl   <- chembl_sample()
  synonyms <- chembl$molecule_synonyms
  trade    <- synonyms[synonyms$syn_type == "TRADE_NAME", ]
  deutetrabenazine <- molregno_of(chembl, "CHEMBL3137326")
  tetrabenazine    <- molregno_of(chembl, "CHEMBL117785")

  expect_true("Austedo" %in% trade$synonyms[trade$molregno == deutetrabenazine])
  expect_false("Austedo" %in% trade$synonyms[trade$molregno == tetrabenazine])
  expect_true("Xenazine" %in% trade$synonyms[trade$molregno == tetrabenazine])
  expect_false("Xenazine" %in% trade$synonyms[trade$molregno == deutetrabenazine])
})

test_that("the hierarchy is returned as chembl_37 records it", {
  chembl    <- chembl_sample()
  hierarchy <- chembl$molecule_hierarchy
  link <- function(chembl_id, column) {
    molregno <- hierarchy[[column]][hierarchy$molregno == molregno_of(chembl, chembl_id)]
    chembl$molecule_dictionary$chembl_id[chembl$molecule_dictionary$molregno == molregno]
  }
  expect_identical(link("CHEMBL3137326", "parent_molregno"), "CHEMBL117785")
  expect_identical(link("CHEMBL3833342", "parent_molregno"), "CHEMBL3301572")
  expect_identical(link("CHEMBL1200563", "parent_molregno"), "CHEMBL1477")
  expect_identical(link("CHEMBL4297545", "parent_molregno"), "CHEMBL4302409")
  # abiraterone acetate is its own parent; abiraterone is its active form
  expect_identical(link("CHEMBL271227", "parent_molregno"), "CHEMBL271227")
  expect_identical(link("CHEMBL271227", "active_molregno"), "CHEMBL254328")
})

test_that("withdrawals come from drug_warning as country and year", {
  chembl    <- chembl_sample()
  countries <- chembl$drug_warning_country
  withdrawn <- countries[countries$molregno == molregno_of(chembl, "CHEMBL1477") &
                           countries$warning_type == "Withdrawn", ]
  expect_gt(nrow(withdrawn), 0)
  expect_true(all(withdrawn$country == "Worldwide"))
  expect_true(all(withdrawn$warning_year == 2001L))
  expect_true(all(countries$warning_id %in% chembl$drug_warning$warning_id))
})

test_that("a target's protein class can be read up to the root", {
  chembl  <- chembl_sample()
  her2    <- chembl$component_sequences$component_id[chembl$component_sequences$accession == "P04626"]
  classes <- chembl$protein_classification
  id   <- chembl$component_class$protein_class_id[chembl$component_class$component_id == her2]
  path <- character()
  while (length(id) == 1L && !is.na(id)) {
    path <- c(classes$pref_name[classes$protein_class_id == id], path)
    id   <- classes$parent_id[classes$protein_class_id == id]
  }
  expect_identical(path, c("Protein class", "Enzyme", "Kinase", "Protein Kinase",
                           "TK protein kinase group", "Tyrosine protein kinase EGFR family"))
})

test_that("the sample records its source metadata", {
  chembl <- chembl_sample()
  meta   <- get_source_metadata(chembl)
  expect_identical(meta$source, "chembl")
  expect_identical(meta$release, "ChEMBL_37")
  expect_identical(meta$release_date, as.Date("2026-05-01"))
  expect_identical(meta$licence, "CC-BY-SA-3.0")
  expect_identical(meta$attribution,
    "ChEMBL data is from http://www.ebi.ac.uk/chembl - the version of ChEMBL is chembl_37.")
  expect_identical(nrow(meta$files[[1]]), 1L)
})

test_that("the caller's release overrides the version table", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("dbparser.data")
  chembl <- suppressMessages(parseChEMBL(
    dbparser.data::dbparser_data_path("chembl", "chembl_37_sample.db"),
    release = "chembl_37", release_date = "2026-05-01"))
  expect_identical(get_source_metadata(chembl)$release, "chembl_37")
})

test_that("the version row is picked out of the component rows", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "version", data.frame(
    name = c("EFO 3.74.0", "ChEMBL_37", "RDKit 2022.09.4"),
    creation_date = c(NA, "2026-05-01 00:00:00.000000", NA)))
  expect_identical(read_chembl_version(con, "version"),
                   list(release = "ChEMBL_37", release_date = "2026-05-01"))
  DBI::dbWriteTable(con, "version", data.frame(name = "EFO 3.74.0", creation_date = NA),
                    overwrite = TRUE)
  expect_identical(read_chembl_version(con, "version")$release, NA_character_)
})
