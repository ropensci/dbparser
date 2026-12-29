#' Datasets parseOpenTargets() reads by default
#'
#' The Open Targets Platform datasets dbparser documents and tests: drugs,
#' mechanisms, warnings and pharmacovigilance; clinical indications and
#' targets; diseases; targets and the target datasets split out of
#' \code{target} in release 26.09; GO terms.
#'
#' @return character vector of dataset (folder) names
#' @family opentargets
#' @export
#' @examples
#' opentargets_datasets()
opentargets_datasets <- function() {
  c("drug_molecule", "drug_mechanism_of_action", "drug_warning",
    "pharmacovigilance", "clinical_indication", "clinical_target", "disease",
    "target", "target_tractability", "target_safety_event", "chemical_probe",
    "homology", "transcript", "go")
}


#' Download Open Targets Platform Datasets
#'
#' Copies dataset folders of an Open Targets Platform release from the
#' Platform's public AWS bucket (\code{open-targets-public-data-releases},
#' \code{eu-west-1}, anonymous access) into \code{dest_dir/<dataset>/}.
#' Existing files are overwritten. Needs the \pkg{arrow} package built with
#' S3 support.
#'
#' @param dest_dir Character. Folder to download into; created if missing.
#' @param release Character. Release, e.g. \code{"26.12"}.
#' @param datasets Character. Dataset folder names; default
#'   \code{\link{opentargets_datasets}()}.
#'
#' @return \code{dest_dir}, invisibly. Stops at the first dataset that fails.
#' @family opentargets
#' @export
#' @examples
#' \dontrun{
#' downloadOpenTargets("ot_data/26.12", release = "26.12")
#' }
downloadOpenTargets <- function(dest_dir,
                                release,
                                datasets = opentargets_datasets()) {
  check_opentargets_packages("arrow")
  check_single_string(dest_dir, "dest_dir")
  check_single_string(release, "release")
  if (!is.character(datasets) || (length(datasets) == 0L)) {
    stop("`datasets` must be a character vector of dataset names.", call. = FALSE)
  }

  bucket <- arrow::s3_bucket("open-targets-public-data-releases",
                             anonymous = TRUE, region = "eu-west-1")
  for (dataset in datasets) {
    target_dir <- file.path(dest_dir, dataset)
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    message(sprintf("Downloading Open Targets %s '%s'...", release, dataset))
    tryCatch(
      arrow::copy_files(bucket$path(sprintf("platform/%s/output/%s", release, dataset)),
                        target_dir),
      error = function(e) {
        stop(sprintf("Download of '%s' failed: %s", dataset, conditionMessage(e)),
             call. = FALSE)
      })
  }
  invisible(dest_dir)
}


#' Parse Open Targets Platform Datasets
#'
#' Reads Open Targets Platform datasets (one folder of parquet files per
#' dataset, as published) and returns a \code{dvobject} with each dataset as a
#' set of flat tables.
#'
#' @details
#' Each dataset is flattened the same way:
#' \itemize{
#'   \item struct columns are unpacked into \code{<struct>_<field>} columns,
#'     including structs inside structs;
#'   \item each array column becomes a child table named
#'     \code{<dataset>_<column>}, keyed by \code{<dataset>_id}: the
#'     parent's \code{id}, else the first of \code{transcriptId},
#'     \code{targetId}, \code{diseaseId} that is unique, else a
#'     \code{surrogate_id} row number added to the parent (so every child
#'     row points to exactly one parent row); the elements' own structs are
#'     unpacked.
#' }
#' Values are not changed, renamed or joined across datasets. A child table
#' holds only real values: a row whose columns other than \code{<dataset>_id}
#' are all empty (NA, or an empty array) is dropped, so a record with no
#' values for a field, such as a molecule with no trade names, has no rows in
#' that child table. A child table is left out when no row has a value.
#'
#' The release and its date are not in the files: pass them. The Platform
#' data are marked CC0 1.0; some integrated sources carry their own terms (the
#' licence page lists them, e.g. ChEMBL under CC BY-SA 3.0). Both are recorded
#' in the object's metadata (see \code{\link{get_source_metadata}}).
#'
#' Needs the \pkg{arrow} and \pkg{tidyr} packages (both in Suggests).
#' Sample files are in the \pkg{dbparser.data} package, installed from
#' \url{https://interstellar-sci.r-universe.dev}.
#'
#' @param data_dir Character. Folder holding one folder per dataset.
#' @param datasets Character or NULL. Datasets to read; NULL reads every
#'   dataset of \code{\link{opentargets_datasets}()} found in \code{data_dir}.
#' @param release Character or NULL. Release, e.g. \code{"26.12"}.
#' @param release_date Date, \code{"YYYY-MM-DD"} or NULL. Release date.
#' @param retrieved_at Date, \code{"YYYY-MM-DD"} or NULL. Download date.
#'
#' @return A \code{dvobject} with one element per dataset; each is a named list
#'   of tibbles, the dataset's own table first (named like the dataset),
#'   then its child tables.
#'
#' @examples
#' if (requireNamespace("dbparser.data", quietly = TRUE) &&
#'     requireNamespace("arrow", quietly = TRUE) &&
#'     requireNamespace("tidyr", quietly = TRUE)) {
#'   ot <- parseOpenTargets(dbparser.data::dbparser_data_path("opentargets", "26.12"),
#'                          datasets     = c("drug_molecule", "drug_warning"),
#'                          release      = "26.12",
#'                          release_date = "2026-12-03")
#'   names(ot$drug_molecule)
#'   get_source_metadata(ot)
#' }
#'
#' @family opentargets
#' @family parsers
#' @export
parseOpenTargets <- function(data_dir,
                             datasets     = NULL,
                             release      = NULL,
                             release_date = NULL,
                             retrieved_at = NULL) {
  # ---- Input validation ----
  check_opentargets_packages(c("arrow", "tidyr"))
  check_single_string(data_dir, "data_dir")
  if (!dir.exists(data_dir)) {
    stop("Open Targets folder not found: ", data_dir, call. = FALSE)
  }
  if (is.null(datasets)) {
    datasets <- intersect(opentargets_datasets(), list.dirs(data_dir, FALSE, FALSE))
  }
  if (!is.character(datasets) || (length(datasets) == 0L)) {
    stop("No Open Targets datasets to read in ", data_dir, call. = FALSE)
  }

  files <- lapply(datasets, function(dataset) {
    found <- sort(list.files(file.path(data_dir, dataset), pattern = "\\.parquet$",
                             recursive = TRUE, full.names = TRUE))
    if (length(found) == 0L) {
      stop(sprintf("No parquet files for '%s' in %s", dataset, data_dir), call. = FALSE)
    }
    found
  })

  # ---- Read and flatten ----
  old_options <- options(arrow.skip_nul = TRUE)
  on.exit(options(old_options), add = TRUE)

  ot_db <- init_dvobject()
  for (i in seq_along(datasets)) {
    message(sprintf("Parsing Open Targets '%s'...", datasets[[i]]))
    raw <- ot_plain(dplyr::collect(arrow::open_dataset(files[[i]])))
    ot_db[[datasets[[i]]]] <- ot_flatten(raw, datasets[[i]])
  }

  # ---- Metadata ----
  set_source_metadata(
    ot_db,
    source_metadata(
      source       = "open_targets",
      source_name  = "Open Targets Platform",
      files        = unlist(files),
      release      = release,
      release_date = release_date,
      retrieved_at = retrieved_at,
      source_url   = "https://platform.opentargets.org/downloads",
      licence      = "CC0-1.0",
      licence_url  = "https://platform-docs.opentargets.org/licence",
      attribution  = paste(
        "Buniello, A. et al. (2025). Open Targets Platform: facilitating",
        "therapeutic hypotheses building in drug discovery. Nucleic Acids",
        "Research. https://academic.oup.com/nar/article/53/D1/D1467/7917960")))
}


#' Flatten one nested dataset into relational tables
#'
#' Port of the Open Targets flattener: unpacks struct columns
#' (\code{<struct>_<field>}) and turns each array column into a child table
#' \code{<parent_name>_<column>} keyed by \code{<parent_name>_id}. Child
#' rows whose value columns are all empty are dropped.
#'
#' @param df data.frame, possibly with struct (data.frame) and list columns
#' @param parent_name name of the dataset
#' @param id_col preferred key column; the key is the first of id_col,
#'   transcriptId, targetId, diseaseId that is unique and has no NA, else an
#'   added surrogate_id (row number)
#' @keywords internal
#' @return named list of tibbles, the parent table first
ot_flatten <- function(df, parent_name, id_col = "id") {
  df <- tibble::as_tibble(df)
  is_key <- function(column) {
    (column %in% names(df)) && !is.list(df[[column]]) &&
      !anyNA(df[[column]]) && (anyDuplicated(df[[column]]) == 0L)
  }
  keys <- Filter(is_key, c(id_col, "transcriptId", "targetId", "diseaseId"))
  if (length(keys) > 0L) {
    id_col <- keys[[1]]
  } else {
    df$surrogate_id <- seq_len(NROW(df))
    id_col <- "surrogate_id"
  }
  foreign_key <- paste0(parent_name, "_id")

  df <- ot_unpack_all(df)

  list_cols <- names(df)[vapply(df, is.list, logical(1))]
  children  <- lapply(list_cols, function(col) ot_child_table(df, id_col, col, foreign_key))
  names(children) <- sprintf("%s_%s", parent_name, list_cols)
  children <- children[vapply(children, NROW, integer(1)) > 0L]

  parent <- df[, setdiff(names(df), list_cols)]
  tables <- list(tibble::as_tibble(parent))
  names(tables) <- parent_name
  c(tables, children)
}


#' Drop arrow's list classes, recursively
#'
#' arrow returns nested arrays as \code{arrow_list} or \code{arrow_large_list}
#' vectors, and the two can't be combined when unnesting. This returns the
#' same values as plain lists and data.frames.
#'
#' @param x a collected column, element or data.frame
#' @keywords internal
#' @return x with plain lists
ot_plain <- function(x) {
  if (is.data.frame(x)) {
    for (j in seq_along(x)) {
      x[[j]] <- ot_plain(x[[j]])
    }
    return(x)
  }
  if (is.list(x)) {
    out <- lapply(unclass(x), function(element) {
      if (is.null(element)) NULL else ot_plain(element)
    })
    names(out) <- names(x)
    return(out)
  }
  x
}


#' Unpack every struct column, including nested structs
#' @param df data.frame
#' @keywords internal
#' @return data.frame without data.frame columns
ot_unpack_all <- function(df) {
  struct_cols <- names(df)[vapply(df, is.data.frame, logical(1))]
  while (length(struct_cols) > 0L) {
    df <- tidyr::unpack(df, cols = dplyr::all_of(struct_cols), names_sep = "_")
    struct_cols <- names(df)[vapply(df, is.data.frame, logical(1))]
  }
  df
}


#' Build one child table from an array column
#'
#' Takes the parent key and one array column, keeps the rows that have a
#' value, unnests the arrays (and arrays inside them), unpacks their structs
#' and drops rows whose value columns are all empty.
#'
#' @param df parent table, structs already unpacked
#' @param id_col the parent's key column
#' @param col the array column
#' @param foreign_key name the key column takes in the child table
#' @keywords internal
#' @return a tibble; it has no rows when the column holds no values
ot_child_table <- function(df, id_col, col, foreign_key) {
  child <- df[, c(id_col, col)]
  names(child)[1] <- foreign_key
  child <- child[!vapply(child[[col]], ot_is_empty_value, logical(1)), ]
  if (NROW(child) > 0L) {
    child <- tidyr::unnest(child, cols = dplyr::all_of(col), keep_empty = TRUE)
    inner_cols <- names(child)[vapply(child, function(x) is.list(x) && !is.data.frame(x),
                                      logical(1))]
    for (inner in inner_cols) {
      child <- tidyr::unnest(child, cols = dplyr::all_of(inner), keep_empty = TRUE)
    }
    child <- ot_drop_empty_rows(ot_unpack_all(child), foreign_key)
  }
  return(tibble::as_tibble(child))
}


#' TRUE when a nested value holds nothing
#'
#' NULL, a zero-length vector, a data frame with no rows, or a value whose
#' leaves are all NA.
#' @param x one element of a list column
#' @keywords internal
#' @return TRUE or FALSE
ot_is_empty_value <- function(x) {
  if (is.null(x)) {
    return(TRUE)
  }
  if (is.data.frame(x)) {
    return(NROW(x) == 0L || all(vapply(x, function(col) all(is.na(unlist(col))), logical(1))))
  }
  length(x) == 0L || all(is.na(unlist(x)))
}


#' Drop child rows whose value columns are all empty
#'
#' A child table holds only real values: a row is kept when at least one
#' column other than the foreign key has a value.
#' @param child child table
#' @param foreign_key name of the key column pointing to the parent
#' @keywords internal
#' @return child without its empty rows
ot_drop_empty_rows <- function(child, foreign_key) {
  value_cols <- setdiff(names(child), foreign_key)
  if (length(value_cols) == 0L || NROW(child) == 0L) {
    return(child)
  }
  empty <- rep(TRUE, NROW(child))
  for (col in value_cols) {
    x <- child[[col]]
    empty <- empty & if (is.list(x)) vapply(x, ot_is_empty_value, logical(1)) else is.na(x)
  }
  child[!empty, , drop = FALSE]
}


#' Stop with a clear message when a Suggests package is missing
#' @param packages package names
#' @keywords internal
#' @return NULL, invisibly
check_opentargets_packages <- function(packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0L) {
    stop("Open Targets support needs the ", paste(missing, collapse = " and "),
         " package", if (length(missing) > 1L) "s", ": install.packages(c(",
         paste(sprintf("\"%s\"", missing), collapse = ", "), "))", call. = FALSE)
  }
  invisible(NULL)
}


#' Stop unless x is one non-NA string
#' @param x value
#' @param arg argument name
#' @keywords internal
#' @return NULL, invisibly
check_single_string <- function(x, arg) {
  if (!is.character(x) || (length(x) != 1L) || is.na(x)) {
    stop("`", arg, "` must be a single character string.", call. = FALSE)
  }
  invisible(NULL)
}
