#' Tables parseChEMBL() reads
#'
#' The ChEMBL tables dbparser reads, with the columns it leaves out (large
#' text no parser output needs).
#'
#' @return named list: table name -> columns left out (character, possibly
#'   empty)
#' @family chembl
#' @export
#' @examples
#' names(chembl_tables())
chembl_tables <- function() {
  list(
    molecule_dictionary    = character(),
    molecule_hierarchy     = character(),
    molecule_synonyms      = character(),
    compound_structures    = "molfile",
    drug_mechanism         = character(),
    drug_warning           = character(),
    target_dictionary      = character(),
    target_components      = character(),
    component_sequences    = "sequence",
    component_class        = character(),
    protein_classification = character()
  )
}


#' Parse the ChEMBL SQLite Database
#'
#' Reads selected tables of a ChEMBL release's SQLite database (molecules and
#' their hierarchy, synonyms and structures; mechanisms; drug warnings;
#' targets, their components and protein classes) and returns them as a
#' \code{dvobject}.
#'
#' @details
#' Tables are returned as ChEMBL has them: same table and column names, same
#' keys (\code{molregno}, \code{tid}, \code{component_id},
#' \code{protein_class_id}), no joins and no inheritance down the molecule
#' hierarchy. A synonym, mechanism or warning stays on the molecule ChEMBL
#' gives it; \code{molecule_hierarchy} is the link table (\code{molregno},
#' \code{parent_molregno}, \code{active_molregno}). Two large text columns
#' are left out (\code{compound_structures.molfile},
#' \code{component_sequences.sequence}; see \code{\link{chembl_tables}()}).
#'
#' Withdrawals are in \code{drug_warning} as ChEMBL records them:
#' \code{warning_type} ("Withdrawn" or "Black Box Warning"),
#' \code{warning_class}, \code{warning_country} and \code{warning_year}.
#' \code{drug_warning_country} has one row per warning and country, split
#' from \code{warning_country} on ";". Nothing is read from
#' \code{warning_description}.
#'
#' The release and its date are read from the database's own \code{version}
#' table when present: of its rows (one per component, e.g. EFO, RDKit), the
#' one named \code{ChEMBL_<number>} (e.g. "ChEMBL_37"); \code{release} and
#' \code{release_date} override them. ChEMBL data are licensed under CC BY-SA
#' 3.0; ChEMBL asks that its IDs be kept and its release shown. Both are
#' recorded in the object's metadata (see \code{\link{get_source_metadata}}).
#'
#' Needs the \pkg{DBI} and \pkg{RSQLite} packages (Suggests). The full
#' database is large (ChEMBL 37: 5.4 GB compressed); reading it needs several
#' GB of memory. Sample data is in the \pkg{dbparser.data} package, installed
#' from \url{https://interstellar-sci.r-universe.dev}.
#'
#' @param sqlite_path Character. Path to the ChEMBL SQLite file
#'   (\code{chembl_NN.db}) or to the release's \code{chembl_NN_sqlite.tar.gz}
#'   (the database is extracted to a temporary folder and removed after).
#' @param release Character or NULL. Release label; default: from the
#'   database's \code{version} table.
#' @param release_date Date, \code{"YYYY-MM-DD"} or NULL. Default: from the
#'   database's \code{version} table.
#' @param retrieved_at Date, \code{"YYYY-MM-DD"} or NULL. Download date.
#'
#' @return A \code{dvobject} with one tibble per table of
#'   \code{\link{chembl_tables}()}, plus \code{drug_warning_country}.
#'
#' @examples
#' if (requireNamespace("dbparser.data", quietly = TRUE) &&
#'     requireNamespace("RSQLite", quietly = TRUE)) {
#'   chembl <- parseChEMBL(
#'     dbparser.data::dbparser_data_path("chembl", "chembl_37_sample.db"))
#'   chembl$molecule_hierarchy
#'   get_source_metadata(chembl)
#' }
#'
#' @family chembl
#' @family parsers
#' @export
parseChEMBL <- function(sqlite_path,
                        release      = NULL,
                        release_date = NULL,
                        retrieved_at = NULL) {
  # ---- Input validation ----
  check_chembl_packages()
  check_single_string(sqlite_path, "sqlite_path")
  if (!file.exists(sqlite_path)) {
    stop("ChEMBL file not found at path: ", sqlite_path, call. = FALSE)
  }

  db_file <- sqlite_path
  if (grepl("\\.tar\\.gz$|\\.tgz$", sqlite_path)) {
    exdir <- tempfile("chembl_")
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
    db_file <- extract_chembl_db(sqlite_path, exdir)
  }

  con <- DBI::dbConnect(RSQLite::SQLite(), db_file, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  present <- DBI::dbListTables(con)
  missing <- setdiff(names(chembl_tables()), present)
  if (length(missing) > 0L) {
    stop("Not a ChEMBL database, or tables missing: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }

  # ---- Read tables ----
  chembl_db <- init_dvobject()
  for (table in names(chembl_tables())) {
    message(sprintf("Reading ChEMBL '%s'...", table))
    chembl_db[[table]] <- read_chembl_table(con, table, chembl_tables()[[table]])
  }
  chembl_db$drug_warning_country <- split_warning_countries(chembl_db$drug_warning)

  # ---- Metadata ----
  version <- read_chembl_version(con, present)
  if (is.null(release)) {
    release <- version$release
  }
  if (is.null(release_date)) {
    release_date <- version$release_date
  }

  set_source_metadata(
    chembl_db,
    source_metadata(
      source       = "chembl",
      source_name  = "ChEMBL (EMBL-EBI)",
      files        = sqlite_path,
      release      = release,
      release_date = release_date,
      retrieved_at = retrieved_at,
      source_url   = "https://ftp.ebi.ac.uk/pub/databases/chembl/ChEMBLdb/releases/",
      licence      = "CC-BY-SA-3.0",
      licence_url  = "https://creativecommons.org/licenses/by-sa/3.0/",
      attribution  = paste0(
        "ChEMBL data is from http://www.ebi.ac.uk/chembl - the version of ChEMBL is ",
        if (is.na(metadata_text(release))) "not recorded" else tolower(release), ".")))
}


#' Read one ChEMBL table, leaving out some columns
#' @param con DBI connection
#' @param table table name
#' @param drop columns to leave out
#' @keywords internal
#' @return tibble
read_chembl_table <- function(con, table, drop = character()) {
  columns <- setdiff(DBI::dbListFields(con, table), drop)
  sql     <- sprintf("SELECT %s FROM %s",
                     paste(DBI::dbQuoteIdentifier(con, columns), collapse = ", "),
                     DBI::dbQuoteIdentifier(con, table))
  tibble::as_tibble(DBI::dbGetQuery(con, sql))
}


#' One row per drug warning and country
#' @param drug_warning the drug_warning table
#' @keywords internal
#' @return tibble with warning_id, molregno, warning_type, warning_year,
#'   country
split_warning_countries <- function(drug_warning) {
  has_country <- !is.na(drug_warning$warning_country) &
    nzchar(trimws(drug_warning$warning_country))
  rows      <- drug_warning[has_country, ]
  countries <- strsplit(rows$warning_country, ";", fixed = TRUE)
  tibble::tibble(
    warning_id   = rep(rows$warning_id, lengths(countries)),
    molregno     = rep(rows$molregno, lengths(countries)),
    warning_type = rep(rows$warning_type, lengths(countries)),
    warning_year = rep(rows$warning_year, lengths(countries)),
    country      = trimws(unlist(countries, use.names = FALSE)))
}


#' Release name and date from ChEMBL's version table
#'
#' The table has one row per component; the release is the row named
#' ChEMBL_<number>. NA when there is not exactly one such row.
#' @param con DBI connection
#' @param present table names in the database
#' @keywords internal
#' @return list with release (character or NA) and release_date (character
#'   "YYYY-MM-DD" or NA)
read_chembl_version <- function(con, present) {
  if (!"version" %in% present) {
    return(list(release = NA_character_, release_date = NA_character_))
  }
  version <- DBI::dbGetQuery(con, "SELECT name, creation_date FROM version")
  version <- version[grepl("^ChEMBL_[0-9]+$", version$name), , drop = FALSE]
  if (NROW(version) != 1L) {
    return(list(release = NA_character_, release_date = NA_character_))
  }
  list(release      = metadata_text(version$name),
       release_date = metadata_text(substr(as.character(version$creation_date), 1, 10)))
}


#' Extract the .db file from a ChEMBL SQLite tarball
#' @param tarball path to chembl_NN_sqlite.tar.gz
#' @param exdir folder to extract into
#' @keywords internal
#' @return path of the extracted .db file
extract_chembl_db <- function(tarball, exdir) {
  members <- utils::untar(tarball, list = TRUE)
  db      <- members[grepl("\\.db$", members)]
  if (length(db) != 1L) {
    stop("Expected one .db file in ", tarball, "; found ", length(db), ".", call. = FALSE)
  }
  message("Extracting ", basename(db), " (this takes a while)...")
  utils::untar(tarball, files = db, exdir = exdir)
  file.path(exdir, db)
}


#' Stop with a clear message when DBI or RSQLite is missing
#' @keywords internal
#' @return NULL, invisibly
check_chembl_packages <- function() {
  packages <- c("DBI", "RSQLite")
  missing  <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0L) {
    stop("ChEMBL support needs the ", paste(missing, collapse = " and "),
         " package", if (length(missing) > 1L) "s", ": install.packages(c(",
         paste(sprintf("\"%s\"", missing), collapse = ", "), "))", call. = FALSE)
  }
  invisible(NULL)
}
