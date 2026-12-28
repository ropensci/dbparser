# parseOpenTargets(): the flattener on a hand-made nested table (no source
# data), and the parser on dbparser.data's Open Targets 26.12 sample.

nested_example <- function() {
  df <- tibble::tibble(
    id   = c("D1", "D2", "D3"),
    name = c("one", "two", "three"))
  df$info     <- data.frame(kind = c("a", "b", "c"),
                            inner = I(data.frame(x = 1:3)))
  df$synonyms <- list(
    data.frame(label = c("uno", "eins"), source = c("es", "de")),
    data.frame(label = character(), source = character()),
    data.frame(label = "drei", source = "de"))
  df$tags <- list(c("t1", "t2"), character(), "t3")
  df
}

test_that("ot_flatten() unpacks structs and splits arrays into child tables", {
  skip_if_not_installed("tidyr")
  tables <- ot_flatten(nested_example(), "drug")

  expect_named(tables, c("drug", "drug_synonyms", "drug_tags"))
  expect_named(tables$drug, c("id", "name", "info_kind", "info_inner_x"))
  expect_identical(tables$drug$info_inner_x, 1:3)

  expect_named(tables$drug_synonyms, c("drug_id", "label", "source"))
  expect_identical(tables$drug_synonyms$drug_id, c("D1", "D1", "D3"))
  expect_identical(tables$drug_tags$tags, c("t1", "t2", "t3"))
  expect_identical(tables$drug_tags$drug_id, c("D1", "D1", "D3"))
})

test_that("ot_flatten() keys children by a unique column, else a row number", {
  skip_if_not_installed("tidyr")
  df <- tibble::tibble(targetId = c("T1", "T1"), event = c("e1", "e2"))
  df$effects <- list(data.frame(direction = "up"), data.frame(direction = "down"))
  tables <- ot_flatten(df, "safety")

  expect_identical(tables$safety$surrogate_id, 1:2)
  expect_identical(tables$safety_effects$safety_id, 1:2)

  df$transcriptId <- c("X1", "X2")
  expect_identical(ot_flatten(df, "transcript")$transcript_effects$transcript_id,
                   c("X1", "X2"))
})

test_that("child tables hold only real values, no empty rows", {
  skip_if_not_installed("tidyr")
  df <- tibble::tibble(id = c("D1", "D2", "D3"))
  df$tradeNames <- list(
    data.frame(label = character(), source = character()),
    data.frame(label = c(NA, "Brand"), source = c(NA, NA)),
    data.frame(label = NA_character_, source = NA_character_))
  df$tags <- list(NA_character_, c("t1", NA), character())
  tables <- ot_flatten(df, "drug")

  expect_identical(tables$drug_tradeNames$drug_id, "D2")
  expect_identical(tables$drug_tradeNames$label, "Brand")
  expect_identical(tables$drug_tags$tags, "t1")

  df$tags <- NULL
  df$tradeNames <- list(data.frame(label = character()), NULL, NULL)
  expect_named(ot_flatten(df, "drug"), "drug")
  expect_named(ot_flatten(tibble::tibble(id = "D1"), "drug"), "drug")
})

test_that("ot_plain() drops arrow list classes and keeps values", {
  x <- structure(list(c("a", "b"), NULL), class = c("arrow_large_list", "list"))
  expect_identical(ot_plain(x), list(c("a", "b"), NULL))
})

test_that("missing Suggests packages give a clear error", {
  expect_error(check_opentargets_packages("no.such.package"),
               "needs the no.such.package package")
})

test_that("parseOpenTargets() checks its folder", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("tidyr")
  expect_error(parseOpenTargets(file.path(tempdir(), "no_such_folder")), "not found")
})

ot_sample <- function() {
  skip_if_not_installed("arrow")
  skip_if_not_installed("tidyr")
  skip_if_not_installed("dbparser.data")
  suppressMessages(parseOpenTargets(
    dbparser.data::dbparser_data_path("opentargets", "26.12"),
    release = "26.12", release_date = "2026-12-03", retrieved_at = "2026-12-28"))
}

test_that("the 26.12 sample parses into the documented tables and columns", {
  testthat::local_edition(3)
  ot <- ot_sample()
  expect_s3_class(ot, "dvobject")
  expect_named(ot, opentargets_datasets(), ignore.order = TRUE)
  schema <- lapply(ot, function(dataset) lapply(dataset, names))
  expect_snapshot(str(schema[sort(names(schema))], list.len = 200))
})

test_that("child tables point to exactly one parent row", {
  ot <- ot_sample()
  expect_true(all(ot$transcript$transcript_exons$transcript_id %in%
                    ot$transcript$transcript$transcriptId))
  expect_true("surrogate_id" %in% names(ot$target_safety_event$target_safety_event))
  expect_identical(anyDuplicated(ot$drug_molecule$drug_molecule$id), 0L)
})

test_that("values are kept as Open Targets has them", {
  ot   <- ot_sample()
  drug <- ot$drug_molecule$drug_molecule
  expect_identical(drug$parentId[drug$id == "CHEMBL3137326"], "CHEMBL117785")
  expect_true(is.na(drug$parentId[drug$id == "CHEMBL271227"]))
  expect_false("CHEMBL3301572" %in% ot$drug_molecule$drug_molecule_tradeNames$drug_molecule_id)
  warning <- ot$drug_warning$drug_warning
  expect_true(all(c("warningType", "country", "year") %in% names(warning)))
})

test_that("no child row in the sample has only empty values", {
  ot <- ot_sample()
  for (dataset in names(ot)) {
    for (table in setdiff(names(ot[[dataset]]), dataset)) {
      child <- ot[[dataset]][[table]]
      kept  <- ot_drop_empty_rows(child, paste0(dataset, "_id"))
      expect_identical(nrow(kept), nrow(child), label = table)
    }
  }
})

test_that("the sample records its source metadata", {
  ot   <- ot_sample()
  meta <- get_source_metadata(ot)
  expect_identical(meta$source, "open_targets")
  expect_identical(meta$release, "26.12")
  expect_identical(meta$release_date, as.Date("2026-12-03"))
  expect_identical(meta$licence, "CC0-1.0")
  expect_identical(meta$licence_url, "https://platform-docs.opentargets.org/licence")
  expect_match(meta$attribution, "Buniello")
  expect_identical(nrow(meta$files[[1]]), length(opentargets_datasets()))
})
