# Generates the old -> new column tables of the "Migrating from 1.x" article
# (vignettes/articles/migrating_from_1x.Rmd).
#
# It runs the DrugBank parsers of dbparser 1.2.0 (the last 1.x release) and of
# this source tree on the bundled sample records and compares the column names
# of each table. The 1.x code is sourced, not installed (its database backends
# are not needed to parse):
#
#   git archive v1.2.0 | tar -x -C /tmp/dbparser-1.2.0
#   Rscript tools/migration_columns.R /tmp/dbparser-1.2.0 . out.csv > tables.md
#
# Needs XML, dplyr, purrr, tibble, progress, readr, DBI and devtools.
args <- commandArgs(TRUE)
v1_dir <- args[1]; v2_dir <- args[2]; out <- args[3]
suppressPackageStartupMessages({library(XML); library(dplyr); library(purrr);
  library(tibble); library(progress); library(readr); library(DBI)})
records <- file.path(v2_dir, "inst/extdata",
  c("drugbank_record.xml", "drugbank_record_biotech.xml",
    "drugbank_record_small_molecule.xml"))
# carriers and transporters are empty in every sample record: also read a
# temporary copy of the small-molecule record with <targets> renamed
sm <- readLines(records[3], warn = FALSE)
for (cett in c("carriers", "transporters")) {
  f <- file.path(tempdir(), paste0("swap_", cett, ".xml"))
  writeLines(gsub("<(/?)targets>", paste0("<\\1", cett, ">"), sm), f)
  records <- c(records, f)
}

# --- 1.x: source the package code into its own environment
v1 <- new.env()
for (f in list.files(file.path(v1_dir, "R"), full.names = TRUE)) sys.source(f, envir = v1)
v1_fns <- sub("export\\((.*)\\)", "\\1",
              grep("^export", readLines(file.path(v1_dir, "NAMESPACE")), value = TRUE))

# --- 2.x: the paths each internal parser fills, read from parseDrugBank's code
src <- readLines(file.path(v2_dir, "R/drugbank_parser.R"))
paths <- list(); block <- NULL; section <- NULL
for (l in src) {
  if (grepl("^parse_drug_nodes", l)) section <- "drugs"
  if (grepl("^parse_references_node", l)) section <- "references"
  if (grepl("^parse_cett_node", l)) section <- "cett"
  m <- regmatches(l, regexec('"(carriers|enzymes|targets|transporters)" %in% cett_options', l))[[1]]
  if (length(m)) block <- m[2]
  m <- regmatches(l, regexec('(\\w+)\\[\\["(\\w+)"\\]\\] <- (\\w+)\\(\\)', l))[[1]]
  if (!length(m) || is.null(section)) next
  lhs <- m[2]; key <- m[3]; fn <- m[4]
  path <- switch(section,
    drugs = if (lhs %in% c("pathway", "reactions")) paste("drugs", lhs, key, sep = "$")
            else paste("drugs", key, sep = "$"),
    references = paste("references", lhs, key, sep = "$"),
    cett = if (lhs == "polypepeptide") paste("cett", block, "polypeptides", key, sep = "$")
           else paste("cett", lhs, key, sep = "$"))
  paths[[fn]] <- path
}
paths[["drug_salts"]] <- "salts"; paths[["drug_products"]] <- "products"

suppressMessages(devtools::load_all(v2_dir, quiet = TRUE))
v2_ns <- asNamespace("dbparser")

cols_of <- function(fun, load, keep_empty = FALSE) {
  out <- character()
  for (r in records) {
    load(r)
    t <- tryCatch(suppressMessages(fun()), error = function(e) NULL)
    if (is.data.frame(t) && (nrow(t) > 0 || keep_empty)) out <- union(out, names(t))
  }
  out
}
load_v1 <- function(r) suppressMessages(v1$read_drugbank_xml_db(r))
load_v2 <- function(r) {
  db <- suppressMessages(read_drugbank_xml_db(r))
  assign("root", XML::xmlRoot(db), envir = v2_ns$pkg_env)
}

rows <- list()
for (fn in names(paths)) {
  v2_cols <- if (exists(fn, v2_ns)) cols_of(get(fn, v2_ns), load_v2, keep_empty = TRUE) else character()
  v1_cols <- if (fn %in% v1_fns) cols_of(get(fn, v1), load_v1) else NA
  rows[[fn]] <- tibble(v2_path = paths[[fn]], function_1x = if (fn %in% v1_fns) fn else NA,
                       v1_columns = paste(v1_cols, collapse = ", "),
                       v2_columns = paste(v2_cols, collapse = ", "))
}
res <- bind_rows(rows)
utils::write.csv(res, out, row.names = FALSE, na = "")

# --- markdown: one row per renamed or added column
split_cols <- function(x) if (is.na(x) || x == "") character() else strsplit(x, ", ")[[1]]
renamed <- c("| 1.x function | 2.x table | 1.x column | 2.x column |",
             "|---|---|---|---|")
no_data <- c("| 1.x function | 2.x table | 2.x columns |", "|---|---|---|")
for (i in seq_len(nrow(res))) {
  old <- split_cols(res$v1_columns[i]); new <- split_cols(res$v2_columns[i])
  fn  <- paste0("`", res$function_1x[i], "()`")
  tbl <- paste0("`", res$v2_path[i], "`")
  if (!length(old)) {
    no_data <- c(no_data, sprintf("| %s | %s | %s |", fn, tbl,
                                  paste0("`", new, "`", collapse = ", ")))
    next
  }
  # unchanged names drop out; the rest pair up in column order
  old_left <- setdiff(old, new); new_left <- setdiff(new, old)
  for (j in seq_len(max(length(old_left), length(new_left)))) {
    o <- if (j <= length(old_left)) paste0("`", old_left[j], "`") else "(new)"
    n <- if (j <= length(new_left)) paste0("`", new_left[j], "`") else "(removed)"
    renamed <- c(renamed, sprintf("| %s | %s | %s | %s |", fn, tbl, o, n))
  }
}
cat("<!-- renamed -->\n", renamed, "", "<!-- no sample data -->", no_data, sep = "\n")
