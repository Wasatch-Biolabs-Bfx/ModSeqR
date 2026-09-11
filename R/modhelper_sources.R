.mod_source_records <- function(paths, samples) {
  paths <- normalizePath(paths, mustWork = TRUE)
  info <- file.info(paths)
  if (any(info$isdir) || anyDuplicated(paths)) stop("Source paths must identify distinct files.")
  checksum <- unname(tools::md5sum(paths))
  if (anyNA(checksum)) stop("Could not fingerprint every source file.")
  data.frame(path = paths, sample_name = samples, size = info$size, mtime = as.numeric(info$mtime), checksum = checksum)
}
.mod_source_view <- function(con) {
  records <- DBI::dbReadTable(con, "_modseqr_sources")
  settings <- DBI::dbReadTable(con, "_modseqr_source_settings")
  # Constant sample labels let DuckDB prune unrelated UNION branches before
  # scanning Parquet, even when a cohort has hundreds of source files.
  branches <- vapply(unique(records$sample_name), function(sample) {
    files <- paste0("[", paste(.mod_qs(con, records$path[records$sample_name == sample]), collapse = ","), "]")
    sprintf(
      "SELECT %s AS sample_name,%s FROM read_parquet(%s,union_by_name=true) s %s",
      .mod_qs(con, sample), settings$projection, files, settings$filter_sql
    )
  }, character(1))
  query <- paste(branches, collapse = " UNION ALL ")
  DBI::dbExecute(con, paste("CREATE OR REPLACE VIEW calls AS", query))
  DBI::dbExecute(con, "ALTER TABLE _modseqr_source_settings ADD COLUMN IF NOT EXISTS view_sql VARCHAR")
  definition <- DBI::dbGetQuery(con, "SELECT sql FROM duckdb_views() WHERE view_name='calls' AND schema_name='main' AND database_name=current_database()")$sql
  DBI::dbExecute(con, paste("UPDATE _modseqr_source_settings SET view_sql=", .mod_qs(con, definition)))
}
.mod_assert_sources <- function(con, checksum = FALSE) {
  if (!DBI::dbExistsTable(con, "_modseqr_sources")) {
    return(invisible(TRUE))
  }
  records <- DBI::dbReadTable(con, "_modseqr_sources")
  info <- file.info(records$path)
  changed <- is.na(info$size) | info$size != records$size | as.numeric(info$mtime) != records$mtime
  if (checksum) {
    actual <- unname(tools::md5sum(records$path))
    changed <- changed | is.na(actual) | actual != records$checksum
  }
  if (any(changed)) {
    .mod_catalog(con)
    .mod_stale_descendants(con, "calls")
    stop("External CH3 files changed or are unavailable. Restore them, or call refresh_mod_sources() to explicitly accept updated files. Existing results are retained.")
  }
  invisible(TRUE)
}
#' Inspect or verify external CH3 sources
#' @param mod_db A mod_db object.
#' @param verify_checksum Re-read file contents to verify stored checksums.
#' @return Source paths, samples, sizes, modification times and checksums.
#' @export
get_mod_sources <- function(mod_db, verify_checksum = FALSE) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (!DBI::dbExistsTable(con, "_modseqr_sources")) {
    return(data.frame())
  }
  if (verify_checksum) .mod_assert_sources(con, TRUE)
  records <- DBI::dbReadTable(con, "_modseqr_sources")
  info <- file.info(records$path)
  records$available <- !is.na(info$size)
  records$changed <- !records$available | info$size != records$size | as.numeric(info$mtime) != records$mtime
  records
}
#' Accept changed external sources or relink identical moved CH3 files
#' @param mod_db A mod_db object using external storage.
#' @param paths Optional new paths, in the order returned by get_mod_sources().
#' @param accept_changes Accept different file contents. FALSE permits only relocation
#'   of files with matching checksums; TRUE marks existing managed results stale.
#' @return Invisibly, mod_db. No summaries are automatically recomputed.
#' @export
refresh_mod_sources <- function(mod_db, paths = NULL, accept_changes = FALSE) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (!DBI::dbExistsTable(con, "_modseqr_sources")) stop("This database does not use external sources.")
  old <- DBI::dbReadTable(con, "_modseqr_sources")
  if (is.null(paths)) paths <- old$path
  if (length(paths) != nrow(old)) stop("Supply one path per source, in manifest order.")
  new <- .mod_source_records(paths, old$sample_name)
  changed <- any(new$checksum != old$checksum)
  if (changed && !isTRUE(accept_changes)) stop("Source contents differ. Set accept_changes=TRUE to accept and mark previous results stale.")
  .mod_catalog(con)
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM _modseqr_sources")
    DBI::dbWriteTable(con, "_modseqr_sources", new, append = TRUE)
    .mod_source_view(con)
    if (changed) .mod_stale_descendants(con, "calls")
  })
  invisible(mod_db)
}

.mod_canonical_sources <- function(con) {
  if (!DBI::dbExistsTable(con, "_modseqr_source_settings")) {
    return(FALSE)
  }
  settings <- DBI::dbReadTable(con, "_modseqr_source_settings")
  if (!"view_sql" %in% names(settings)) {
    return(FALSE)
  }
  definition <- DBI::dbGetQuery(con, "SELECT sql FROM duckdb_views() WHERE view_name='calls' AND schema_name='main' AND database_name=current_database()")$sql
  length(definition) == 1 && identical(definition, settings$view_sql)
}
