#' Convert stored calls to durable external Parquet
#' @param mod_db A mod_db object.
#' @param directory New directory for projected call files, beside the database by default.
#' @param row_group_size Parquet row-group target, at least 2048 rows.
#' @details Writes one chromosome-sorted file per sample and verifies all rows before
#' replacing calls with an external view. The old table is retained in the catalog.
#' Conversion needs temporary disk space for both representations.
#' @return Invisibly, mod_db.
#' @export
convert_mod_storage <- function(mod_db, directory = NULL, row_group_size = 131072) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  if (DBI::dbExistsTable(con, "_modseqr_sources")) {
    .mod_catalog(con)
    pending <- DBI::dbGetQuery(con, "SELECT * FROM _modseqr_runs WHERE kind='conversion' AND status IN ('running','failed') ORDER BY created_at DESC LIMIT 1")
    if (nrow(pending) && DBI::dbExistsTable(con, pending$result_table)) {
      .mod_assert_sources(con, TRUE)
      .mod_publish(con, pending)
      return(invisible(mod_db))
    }
    stop("Database already has external sources.")
  }
  row_group_size <- .window_integer(row_group_size, "row_group_size")
  if (row_group_size < 2048) stop("row_group_size must be at least 2048.")
  directory <- directory %||% paste0(normalizePath(mod_db$db_file), ".converted")
  run <- .mod_start_run(mod_db, "conversion", "calls", "storage_conversion", list(directory = directory, row_group_size = row_group_size), reuse = TRUE)
  on.exit(.mod_fail_run(con, run), add = TRUE)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  directory <- normalizePath(directory)
  samples <- DBI::dbGetQuery(con, "SELECT DISTINCT sample_name FROM calls ORDER BY sample_name")$sample_name
  if (anyNA(samples) || !length(samples)) stop("Conversion requires nonempty, named samples.")
  records <- vector("list", length(samples))
  for (i in seq_along(samples)) {
    file <- file.path(directory, paste0(.mod_key(con, list(run$run_id, samples[i])), ".ch3"))
    unit <- as.character(i)
    if (!.mod_job_done(con, run$run_id, unit) || !file.exists(file)) {
      if (file.exists(file)) unlink(file)
      .mod_resource_guard()
      DBI::dbExecute(con, sprintf("COPY (SELECT * EXCLUDE(sample_name) FROM calls WHERE sample_name=%s ORDER BY chrom,start) TO %s (FORMAT parquet,ROW_GROUP_SIZE %s)", qs(samples[i]), qs(file), row_group_size))
      .mod_job_finish(con, run$run_id, unit)
      .mod_batch_completed(run$run_id, unit)
    }
    records[[i]] <- .mod_source_records(file, samples[i])
  }
  records <- do.call(rbind, records)
  projection <- paste(qi(setdiff(DBI::dbListFields(con, "calls"), "sample_name")), collapse = ",")
  .mod_catalog(con)
  DBI::dbWithTransaction(con, {
    backup <- paste0("_modseqr_previous_", run$run_id)
    before <- .mod_input_signature(con, "calls")
    DBI::dbExecute(con, paste("ALTER TABLE calls RENAME TO", qi(backup)))
    DBI::dbWriteTable(con, "_modseqr_sources", records)
    DBI::dbWriteTable(con, "_modseqr_source_settings", data.frame(storage = "external", projection = projection, filter_sql = ""))
    .mod_source_view(con)
    after <- .mod_fingerprint(con, "SELECT * FROM calls")
    if (!identical(before, after)) stop("Conversion verification failed; original calls preserved.")
    DBI::dbWriteTable(con, run$result_table, records)
    # Register the owned former representation for explicit pruning.
    DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_storage_backups (table_name VARCHAR PRIMARY KEY)")
    DBI::dbExecute(con, paste0("INSERT INTO _modseqr_storage_backups VALUES (", qs(backup), ")"))
  })
  .mod_publish(con, run)
  invisible(mod_db)
}

#' Add immutable CH3 files to an external project
#' @param mod_db A mod_db object using external storage.
#' @param ch3_files Named vector of individual CH3 paths; names are sample names.
#' @param append_to_samples Allow additional files for existing sample names.
#' @return Invisibly, mod_db. Dependent analyses are marked stale.
#' @export
add_mod_samples <- function(mod_db, ch3_files, append_to_samples = FALSE) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (!DBI::dbExistsTable(con, "_modseqr_sources")) stop("Convert to external storage first.")
  .mod_assert_sources(con)
  if (!length(ch3_files) || is.null(names(ch3_files)) || anyNA(names(ch3_files)) || any(!nzchar(names(ch3_files)))) stop("Supply named CH3 file paths.")
  new <- .mod_source_records(unname(ch3_files), names(ch3_files))
  old <- DBI::dbReadTable(con, "_modseqr_sources")
  if (any(new$path %in% old$path)) stop("These files are already registered.")
  if (!isTRUE(append_to_samples) && any(new$sample_name %in% old$sample_name)) stop("Sample already exists; explicitly use append_to_samples=TRUE for additional shards.")
  fields <- DBI::dbListFields(con, "calls")
  .mod_catalog(con)
  DBI::dbWithTransaction(con, {
    DBI::dbWriteTable(con, "_modseqr_sources", new, append = TRUE)
    .mod_update_source_schema(con, c(old$path, new$path))
    .mod_source_view(con)
    if (!identical(fields, DBI::dbListFields(con, "calls"))) stop("Source schema changed.")
    # Bind each branch separately, so union-by-name cannot hide absent required fields.
    settings <- DBI::dbReadTable(con, "_modseqr_source_settings")
    for (file in new$path) DBI::dbGetQuery(con, sprintf("SELECT %s FROM read_parquet(%s) %s LIMIT 0", settings$projection, .mod_qs(con, file), settings$filter_sql))
    .mod_stale_descendants(con, "calls")
  })
  invisible(mod_db)
}

.mod_copy_tree <- function(from, to) {
  if (!dir.exists(from)) {
    return(invisible(NULL))
  }
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  files <- list.files(from, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  for (f in files) {
    dest <- file.path(to, basename(f))
    if (dir.exists(f)) .mod_copy_tree(f, dest) else if (!file.copy(f, dest, overwrite = FALSE, copy.date = TRUE)) stop("Could not copy ", f)
  }
}
#' Package a database and its durable dependencies
#' @param mod_db A mod_db object.
#' @param directory New destination project directory; must not exist.
#' @details Includes CH3 sources, recovery files and reusable read layouts. Scratch
#' spills are excluded. Run with no concurrent analyses. The package is a portable
#' directory, not a compressed archive; open it with open_mod_project().
#' @return The project directory invisibly.
#' @export
pack_mod_project <- function(mod_db, directory) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (file.exists(directory)) stop("Destination already exists.")
  .mod_assert_sources(con, TRUE)
  parent <- dirname(directory)
  dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  stage <- tempfile(".modseqr-package-", tmpdir = parent)
  dir.create(stage)
  on.exit(if (dir.exists(stage)) unlink(stage, recursive = TRUE), add = TRUE)
  dbname <- basename(mod_db$db_file)
  DBI::dbExecute(con, "CHECKPOINT")
  if (!file.copy(mod_db$db_file, file.path(stage, dbname))) stop("Database snapshot copy failed.")
  for (suffix in c(".jobs", ".layouts")) .mod_copy_tree(paste0(mod_db$db_file, suffix), file.path(stage, paste0(dbname, suffix)))
  # Layouts store a path relative to the database directory (with a .layouts prefix).
  source_paths <- character()
  checksums <- character()
  if (DBI::dbExistsTable(con, "_modseqr_sources")) {
    records <- DBI::dbReadTable(con, "_modseqr_sources")
    dir.create(file.path(stage, "sources"))
    source_paths <- file.path("sources", paste0(seq_len(nrow(records)), ".ch3"))
    for (i in seq_len(nrow(records))) if (!file.copy(records$path[i], file.path(stage, source_paths[i]), copy.date = TRUE)) stop("Source copy failed.")
    checksums <- records$checksum
    if (!identical(unname(tools::md5sum(file.path(stage, source_paths))), checksums)) stop("Source changed during packaging.")
  }
  saveRDS(list(version = 1, db = dbname, sources = source_paths, checksums = checksums), file.path(stage, "project.rds"))
  if (!file.rename(stage, directory)) stop("Could not publish project directory.")
  invisible(normalizePath(directory))
}
#' Open a portable ModSeqR project
#' @param directory A directory created by pack_mod_project().
#' @param ... Resource settings forwarded to connect_mod_db().
#' @return A connected mod_db object with relocated source and recovery paths.
#' @export
open_mod_project <- function(directory, ...) {
  directory <- normalizePath(directory, mustWork = TRUE)
  manifest <- readRDS(file.path(directory, "project.rds"))
  paths <- c(manifest$db, manifest$sources)
  if (!identical(manifest$version, 1) || any(grepl("(^[/\\\\]|(^|[/\\\\])\\.\\.([/\\\\]|$))", paths))) stop("Invalid project manifest.")
  if (!identical(unname(tools::md5sum(file.path(directory, manifest$sources))), manifest$checksums)) stop("Project sources failed checksum verification.")
  db <- connect_mod_db(file.path(directory, manifest$db), ...)
  if (length(manifest$sources)) db <- refresh_mod_sources(db, file.path(directory, manifest$sources))
  con <- .get_con(db)
  if (DBI::dbExistsTable(con, "_modseqr_runs")) {
    runs <- DBI::dbGetQuery(con, "SELECT run_id FROM _modseqr_runs")$run_id
    for (id in runs) DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET work_dir=", .mod_qs(con, file.path(paste0(db$db_file, ".jobs"), id)), " WHERE run_id=", .mod_qs(con, id)))
  }
  db
}

#' Inspect and prune owned recovery and previous-result storage
#' @param mod_db A mod_db object.
#' @param execute FALSE returns a deletion plan; TRUE removes those owned artifacts.
#' @param previous Include superseded tables and conversion backups.
#' @param caches Include unused managed position/QC caches and cache-union views.
#' @param layouts Include reusable read layouts when no run is running or failed.
#' @details Never removes source CH3 files or current output tables. Dropping tables
#' does not promise immediate DuckDB file shrinkage. Failed jobs are retained.
#' @return Data frame of candidate artifact types and names.
#' @export
prune_mod_storage <- function(mod_db, execute = FALSE, previous = FALSE, layouts = FALSE, caches = FALSE) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  .mod_catalog(con)
  runs <- DBI::dbReadTable(con, "_modseqr_runs")
  states <- c("abandoned", if (previous) "superseded")
  candidates <- runs[runs$status %in% states, , drop = FALSE]
  cache_runs <- if (caches) runs[runs$kind %in% c("positions", "qc-panel", "qc-exact", "qc-distribution") & startsWith(runs$output_table, "cache_") & runs$status %in% c("complete", "stale"), , drop = FALSE] else runs[FALSE, ]
  candidates <- rbind(candidates, cache_runs)
  tables <- intersect(candidates$result_table, DBI::dbListTables(con))
  # Current outputs and dependencies explicitly naming historical tables remain live.
  live <- runs[runs$status %in% c("running", "failed", "complete", "stale") & !runs$run_id %in% cache_runs$run_id, , drop = FALSE]
  protected <- c(live$result_table, live$output_table, live$input_table)
  if (DBI::dbExistsTable(con, "_modseqr_dependencies") && nrow(live)) protected <- c(protected, DBI::dbGetQuery(con, paste0("SELECT input_table FROM _modseqr_dependencies WHERE run_id IN (", paste(.mod_qs(con, live$run_id), collapse = ","), ")"))$input_table)
  schemas <- character()
  active_windows <- FALSE
  if (DBI::dbExistsTable(con, "_modseqr_window_runs")) {
    windows <- DBI::dbReadTable(con, "_modseqr_window_runs")
    active_windows <- any(windows$status %in% c("running", "failed"))
    current <- windows[windows$status %in% c("running", "failed", "complete", "stale"), , drop = FALSE]
    protected <- c(protected, current$input_table, current$output_table, current$result_table)
    old <- windows[windows$status %in% states, , drop = FALSE]
    tables <- union(tables, intersect(old$result_table, DBI::dbListTables(con)))
    schemas <- old$stage_schema[startsWith(old$stage_schema, "_modseqr_")]
  }
  views <- character()
  if (DBI::dbExistsTable(con, "_modseqr_cache_views")) {
    edges <- DBI::dbReadTable(con, "_modseqr_cache_views")
    repeat {
      more <- union(protected, edges$input_table[edges$view_name %in% protected])
      if (length(more) == length(unique(protected))) break
      protected <- more
    }
    if (caches) views <- setdiff(unique(edges$view_name), protected)
  }
  if (previous && DBI::dbExistsTable(con, "_modseqr_storage_backups")) tables <- union(tables, DBI::dbReadTable(con, "_modseqr_storage_backups")$table_name)
  tables <- setdiff(tables, protected)
  dirs <- file.path(paste0(normalizePath(mod_db$db_file), ".jobs"), candidates$run_id)
  dirs <- dirs[dir.exists(dirs)]
  layout_ids <- character()
  if (layouts && DBI::dbExistsTable(con, "_modseqr_layouts") && !any(runs$status %in% c("running", "failed")) && !active_windows) {
    l <- DBI::dbReadTable(con, "_modseqr_layouts")
    layout_ids <- l$layout_id
    # Reconstruct owned paths from IDs rather than trusting stored absolute paths.
    dirs <- c(dirs, file.path(paste0(normalizePath(mod_db$db_file), ".layouts"), layout_ids))
  }
  plan <- data.frame(type = c(rep("table", length(tables)), rep("view", length(views)), rep("schema", length(schemas)), rep("directory", length(dirs))), name = c(tables, views, schemas, dirs))
  if (isTRUE(execute)) {
    DBI::dbWithTransaction(con, {
      for (v in views) DBI::dbExecute(con, paste("DROP VIEW IF EXISTS", .mod_qi(con, v)))
      for (s in schemas) DBI::dbExecute(con, paste("DROP SCHEMA IF EXISTS", .mod_qi(con, s), "CASCADE"))
      for (t in tables) {
        DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", .mod_qi(con, t)))
        DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET status='pruned' WHERE result_table=", .mod_qs(con, t)))
      }
      if (length(layout_ids)) DBI::dbExecute(con, paste0("DELETE FROM _modseqr_layouts WHERE layout_id IN (", paste(.mod_qs(con, layout_ids), collapse = ","), ")"))
    })
    for (d in dirs) unlink(d, recursive = TRUE)
  }
  plan
}
