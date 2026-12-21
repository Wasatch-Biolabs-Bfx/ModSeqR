#' Export a table to CSV or Parquet with durable partition recovery
#'
#' Exports a single table from a mod database to a CSV file using DuckDB's
#' native \code{COPY} command (efficient; does not pull data into R).
#'
#' @param mod_db A string. The path to the \code{.mod.db} DuckDB database.
#' @param table_name A string specifying the table to export from the database.
#'   Default is \code{"positions"}.
#' @param out_path A string. Either a directory path (the file is named
#'   \code{<table_name>.csv} automatically) or a full \code{.csv} file path.
#' @param table Deprecated. Use \code{table_name} instead.
#'
#' @details
#' Exports run in DuckDB. Completed partition files have checksums and survive
#' interruption. A sibling staging directory is published after all parts finish;
#' existing destinations are retained under a sibling previous-version name when
#' overwrite=TRUE. Single-file output has one checkpoint; partition_by enables
#' finer recovery. Keep the database and sibling staging files together to resume.
#'
#' @param format CSV (default) or Parquet.
#' @param partition_by Optional column names; produces a directory with one file per combination.
#' @param columns Optional projected columns to export.
#' @param row_group_size Parquet row-group target, at least 2048.
#' @param resume Resume completed partition files after checksum verification.
#' @param overwrite Replace an existing destination after retaining a sibling previous version; default FALSE.
#' @return Invisibly returns the \code{"mod_db"} object (connection closed on return).
#'   \code{last_result} is set to the output file path (character).
#'
#' @importFrom DBI dbExistsTable dbQuoteIdentifier dbQuoteString dbExecute
#'
#' @export

export_mod_table <- function(mod_db, table_name = "positions", out_path, table = NULL,
                             format = c("csv", "parquet"), partition_by = NULL, columns = NULL,
                             row_group_size = 131072, resume = TRUE, overwrite = FALSE) {
  if (!is.null(table)) table_name <- table
  format <- match.arg(format)
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  fields <- DBI::dbListFields(con, table_name)
  if (!length(fields)) stop("Input table does not exist.")
  if (is.null(columns)) columns <- fields
  if (!all(c(columns, partition_by) %in% fields)) stop("Unknown export columns/partition keys.")
  row_group_size <- .window_integer(row_group_size, "row_group_size")
  if (row_group_size < 2048) stop("row_group_size must be at least 2048.")
  partitioned <- length(partition_by) > 0
  if (!partitioned && !grepl(paste0("\\.", format, "$"), out_path, ignore.case = TRUE)) out_path <- file.path(out_path, paste0(table_name, ".", format))
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(normalizePath(dirname(out_path)), basename(out_path))
  name <- paste0("export_", .mod_key(con, out_path))
  run <- .mod_start_run(mod_db, "export", table_name, name, list(out_path, format, partition_by, columns, row_group_size), resume = resume, reuse = FALSE)
  on.exit(.mod_fail_run(con, run), add = TRUE)
  stage <- file.path(dirname(out_path), paste0(".", basename(out_path), ".", run$run_id, ".staging"))
  backup <- file.path(dirname(out_path), paste0(".", basename(out_path), ".", run$run_id, ".previous"))
  manifest <- if (DBI::dbExistsTable(con, run$result_table)) DBI::dbReadTable(con, run$result_table) else data.frame()
  parts <- if (partitioned) DBI::dbGetQuery(con, paste("SELECT DISTINCT", paste(qi(partition_by), collapse = ","), "FROM", qi(table_name), "ORDER BY ALL")) else data.frame(part = 1)
  if (!nrow(parts)) parts <- data.frame(part = 1)
  # A matching first partition is not proof that the replacement finished.
  complete_manifest <- nrow(manifest) == nrow(parts) && setequal(manifest$unit, as.character(seq_len(nrow(parts))))
  complete_destination <- !partitioned || setequal(list.files(out_path, all.files = TRUE, no.. = TRUE, recursive = TRUE), manifest$file)
  published <- complete_manifest && complete_destination && file.exists(out_path) && all(vapply(seq_len(nrow(manifest)), function(i) {
    path <- if (partitioned) file.path(out_path, manifest$file[i]) else out_path
    file.exists(path) && identical(unname(tools::md5sum(path)), manifest$checksum[i])
  }, logical(1)))
  if (!published) {
    if (file.exists(out_path) && !overwrite) stop("Export destination exists; use overwrite=TRUE to retain it as a previous version and replace it.")
    dir.create(stage, recursive = TRUE, showWarnings = FALSE)
    for (i in seq_len(nrow(parts))) {
      unit <- as.character(i)
      file <- paste0(sprintf("part-%08d", i), ".", format)
      path <- file.path(stage, file)
      old <- if (nrow(manifest)) manifest[manifest$unit == unit, , drop = FALSE] else data.frame()
      if (.mod_job_done(con, run$run_id, unit) && nrow(old) && file.exists(path) && identical(unname(tools::md5sum(path)), old$checksum)) next
      clause <- if (partitioned && all(partition_by %in% names(parts))) paste(vapply(partition_by, function(k) paste(qi(k), "IS NOT DISTINCT FROM", if (is.na(parts[[k]][i])) "NULL" else qs(parts[[k]][i])), character(1)), collapse = " AND ") else "TRUE"
      if (file.exists(path)) unlink(path)
      .mod_resource_guard()
      DBI::dbExecute(con, paste0("COPY (SELECT ", paste(qi(columns), collapse = ","), " FROM ", qi(table_name), " WHERE ", clause, ") TO ", qs(path), " (FORMAT ", format, if (format == "csv") ",HEADER true" else paste0(",ROW_GROUP_SIZE ", row_group_size), ")"))
      row <- data.frame(unit = unit, file = file, checksum = unname(tools::md5sum(path)))
      DBI::dbWithTransaction(con, {
        if (DBI::dbExistsTable(con, run$result_table)) DBI::dbExecute(con, paste("DELETE FROM", qi(run$result_table), "WHERE unit=", qs(unit)))
        DBI::dbWriteTable(con, run$result_table, row, append = DBI::dbExistsTable(con, run$result_table))
        .mod_job_finish(con, run$run_id, unit)
      })
      .mod_batch_completed(run$run_id, unit)
      message("Export: ", i, "/", nrow(parts), " partitions")
    }
    if (file.exists(out_path)) {
      if (file.exists(backup)) stop("Previous export backup already exists; preserve it before retrying.")
      if (!file.rename(out_path, backup)) stop("Could not retain previous export.")
    }
    from <- if (partitioned) stage else file.path(stage, paste0("part-00000001.", format))
    if (!file.rename(from, out_path)) {
      if (file.exists(backup) && !file.exists(out_path)) file.rename(backup, out_path)
      stop("Could not publish export; staged files retained.")
    }
    if (!partitioned) unlink(stage, recursive = TRUE)
  }
  .mod_publish(con, run)
  if (dir.exists(stage)) unlink(stage, recursive = TRUE)
  mod_db$last_result <- out_path
  invisible(mod_db)
}
