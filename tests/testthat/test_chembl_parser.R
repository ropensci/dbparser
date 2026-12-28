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
