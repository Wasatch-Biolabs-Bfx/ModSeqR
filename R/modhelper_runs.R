# Shared persistent result/recovery catalog. Input signatures never collect rows.
.mod_qi <- function(con, x) as.character(DBI::dbQuoteIdentifier(con, x))
.mod_qs <- function(con, x) as.character(DBI::dbQuoteString(con, as.character(x)))
.mod_key <- function(con, x) DBI::dbGetQuery(con, paste0("SELECT md5(", .mod_qs(con, .window_signature(x)), ") AS id"))$id
.mod_catalog <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_runs (
    run_id VARCHAR PRIMARY KEY, kind VARCHAR, input_table VARCHAR, output_table VARCHAR,
    signature VARCHAR, parameters VARCHAR, result_table VARCHAR, work_dir VARCHAR,
    status VARCHAR, phase VARCHAR, previous_table VARCHAR, result_signature VARCHAR,
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_jobs (
    run_id VARCHAR, unit VARCHAR, PRIMARY KEY(run_id, unit))")
}
.mod_fingerprint <- function(con, query) {
  cols <- DBI::dbGetQuery(con, paste0("SELECT * FROM (", query, ") s LIMIT 0"))
  h <- paste0("hash(", paste(.mod_qi(con, names(cols)), collapse = ","), ")")
  .window_signature(list(schema = lapply(cols, class), rows = DBI::dbGetQuery(con, sprintf("SELECT COUNT(*)::VARCHAR n,
    BIT_XOR(%s)::VARCHAR x, SUM(%s::HUGEINT)::VARCHAR s FROM (%s) t", h, h, query))))
}
.mod_input_signature <- function(con, input_table) {
  if (identical(input_table, "calls") && DBI::dbExistsTable(con, "_modseqr_sources")) {
    .mod_assert_sources(con)
    settings <- DBI::dbReadTable(con, "_modseqr_source_settings")
    if (settings$storage == "external" && .mod_canonical_sources(con)) {
      return(.window_signature(list(
        DBI::dbGetQuery(con, "SELECT sample_name, checksum FROM _modseqr_sources ORDER BY sample_name,checksum"), settings[c("storage", "projection", "filter_sql")]
      )))
    }
  }
  .mod_fingerprint(con, paste("SELECT * FROM", .mod_qi(con, input_table)))
}
.mod_start_run <- function(mod_db, kind, input_table, output_table, parameters,
                           resume = TRUE, reuse = FALSE, overwrite = TRUE, signature = NULL, allow_inplace = FALSE) {
  for (flag in c("resume", "reuse", "overwrite")) {
    value <- get(flag)
    if (!is.logical(value) || length(value) != 1 || is.na(value)) stop(flag, " must be TRUE or FALSE.")
  }
  .mod_resource_guard()
  con <- .get_con(mod_db)
  .mod_catalog(con)
  if (!is.character(output_table) || length(output_table) != 1 || is.na(output_table) ||
    !nzchar(output_table) || startsWith(output_table, "_modseqr_") || (!allow_inplace && input_table == output_table)) {
    stop("Choose distinct, non-reserved input/output names.")
  }
  if (is.null(signature)) signature <- .mod_input_signature(con, input_table)
  parameters <- .window_signature(list(version = 1L, parameters))
  old <- DBI::dbGetQuery(con, paste0(
    "SELECT * FROM _modseqr_runs WHERE output_table=",
    .mod_qs(con, output_table), " ORDER BY created_at DESC"
  ))
  pending <- old[old$status %in% c("running", "failed"), , drop = FALSE]
  complete <- old[old$status %in% c("complete", "stale"), , drop = FALSE]
  # Older versions fingerprinted all calls after DuckDB rebalanced an external
  # UNION view on reopen. Preserve that signature for existing matching jobs;
  # newly created jobs use the cheaper, now-stable source manifest signature.
  candidate <- if (resume && nrow(pending)) pending[1, , drop = FALSE] else if (reuse && nrow(complete)) complete[1, , drop = FALSE] else NULL
  if (!is.null(candidate) && identical(input_table, "calls") &&
    candidate$parameters == parameters && candidate$kind == kind && candidate$input_table == input_table &&
    candidate$signature != signature && .mod_is_content_signature(candidate$signature) &&
    .mod_canonical_sources(con)) {
    legacy <- .mod_fingerprint(con, paste("SELECT * FROM", .mod_qi(con, input_table)))
    if (identical(candidate$signature, legacy)) signature <- legacy
  }
  if (reuse && !(resume && nrow(pending)) && nrow(complete) && DBI::dbExistsTable(con, output_table)) {
    same <- complete$signature[1] == signature && complete$parameters[1] == parameters && complete$kind[1] == kind && complete$input_table[1] == input_table
    if (same && complete$result_signature[1] == .mod_input_signature(con, output_table)) {
      DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET status='complete' WHERE run_id=", .mod_qs(con, complete$run_id[1])))
      complete$reused <- TRUE
      return(complete[1, , drop = FALSE])
    }
  }
  if (DBI::dbExistsTable(con, output_table) && !overwrite) stop("Output table exists; choose a new name or overwrite=TRUE.")
  if (resume && nrow(pending)) {
    run <- pending[1, , drop = FALSE]
    if (run$signature != signature || run$parameters != parameters || run$kind != kind || run$input_table != input_table) {
      stop("Cannot resume: input contents or parameters changed. Choose another output or resume=FALSE.")
    }
    # Copied/moved databases must not publish into or delete the original's workspace.
    run$work_dir <- file.path(paste0(normalizePath(mod_db$db_file, mustWork = FALSE), ".jobs"), run$run_id)
    DBI::dbExecute(con, paste0(
      "UPDATE _modseqr_runs SET status='running',work_dir=",
      .mod_qs(con, run$work_dir), " WHERE run_id=", .mod_qs(con, run$run_id)
    ))
  } else {
    id <- basename(tempfile("r"))
    run <- data.frame(
      run_id = id, kind = kind, input_table = input_table, output_table = output_table,
      signature = signature, parameters = parameters, result_table = paste0("_modseqr_result_", id),
      work_dir = file.path(paste0(normalizePath(mod_db$db_file, mustWork = FALSE), ".jobs"), id),
      status = "running", phase = "compute", stringsAsFactors = FALSE
    )
    DBI::dbWithTransaction(con, {
      if (nrow(pending)) {
        DBI::dbExecute(con, paste0(
          "UPDATE _modseqr_runs SET status='abandoned' WHERE output_table=",
          .mod_qs(con, output_table), " AND status IN ('running','failed')"
        ))
      }
      DBI::dbWriteTable(con, "_modseqr_runs", run, append = TRUE)
    })
  }
  run$reused <- FALSE
  run
}

# Signatures are package-owned, version-2 serialized metadata encoded as hex.
# Malformed or unrelated records never enable the legacy compatibility path.
.mod_is_content_signature <- function(value) {
  if (length(value) != 1L || is.na(value) || nchar(value) > 1e6 ||
    nchar(value) %% 2L != 0L || !grepl("^[0-9a-f]+$", value)) return(FALSE)
  decoded <- tryCatch({
    bytes <- substring(value, seq.int(1L, nchar(value), 2L), seq.int(2L, nchar(value), 2L))
    unserialize(as.raw(strtoi(bytes, base = 16L)))
  }, error = function(e) NULL)
  is.list(decoded) && identical(names(decoded), c("schema", "rows"))
}
.mod_fail_run <- function(con, run) {
  try(DBI::dbExecute(con, paste0(
    "UPDATE _modseqr_runs SET status='failed' WHERE run_id=",
    .mod_qs(con, run$run_id), " AND status='running'"
  )), silent = TRUE)
}
.mod_job_done <- function(con, id, unit) {
  if (is.null(id)) {
    return(FALSE)
  }
  DBI::dbGetQuery(con, paste0(
    "SELECT COUNT(*) n FROM _modseqr_jobs WHERE run_id=",
    .mod_qs(con, id), " AND unit=", .mod_qs(con, unit)
  ))$n > 0
}
.mod_job_finish <- function(con, id, unit) {
  if (!is.null(id)) {
    DBI::dbExecute(con, paste0(
      "INSERT INTO _modseqr_jobs VALUES (",
      .mod_qs(con, id), ",", .mod_qs(con, unit), ") ON CONFLICT DO NOTHING"
    ))
  }
}
.mod_batch_completed <- function(run_id, unit) invisible(NULL)
.mod_publish <- function(con, run) {
  result_signature <- .mod_input_signature(con, run$result_table)
  DBI::dbWithTransaction(con, {
    backup <- NA_character_
    if (DBI::dbExistsTable(con, run$output_table)) {
      backup <- paste0("_modseqr_previous_", run$run_id)
      relation <- if (DBI::dbGetQuery(con, paste0("SELECT COUNT(*) n FROM duckdb_views() WHERE view_name=", .mod_qs(con, run$output_table), " AND schema_name='main'"))$n > 0) "VIEW" else "TABLE"
      DBI::dbExecute(con, sprintf("ALTER %s %s RENAME TO %s", relation, .mod_qi(con, run$output_table), .mod_qi(con, backup)))
      DBI::dbExecute(con, paste0(
        "UPDATE _modseqr_runs SET status='superseded', result_table=", .mod_qs(con, backup),
        " WHERE output_table=", .mod_qs(con, run$output_table), " AND status IN ('complete','stale')"
      ))
      if (DBI::dbExistsTable(con, "_modseqr_window_runs")) {
        DBI::dbExecute(con, paste0(
          "UPDATE _modseqr_window_runs SET status='superseded',result_table=", .mod_qs(con, backup),
          " WHERE output_table=", .mod_qs(con, run$output_table), " AND status IN ('complete','stale')"
        ))
      }
      .mod_stale_descendants(con, run$output_table)
    }
    DBI::dbExecute(con, sprintf("ALTER TABLE %s RENAME TO %s", .mod_qi(con, run$result_table), .mod_qi(con, run$output_table)))
    DBI::dbExecute(con, paste0(
      "UPDATE _modseqr_runs SET status='complete',phase='complete', result_table=",
      .mod_qs(con, run$output_table), ",previous_table=", if (is.na(backup)) "NULL" else .mod_qs(con, backup),
      ",result_signature=", .mod_qs(con, result_signature), " WHERE run_id=", .mod_qs(con, run$run_id)
    ))
  })
  if (dir.exists(run$work_dir)) unlink(run$work_dir, recursive = TRUE)
}
#' Inspect analysis recovery and reusable result status
#' @param mod_db A mod_db object.
#' @return A data frame of runs, phases, completed job counts, versions and status.
#' @export
get_mod_run_status <- function(mod_db) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  .mod_catalog(con)
  DBI::dbGetQuery(con, "SELECT r.run_id,r.kind,r.input_table,r.output_table,r.status,r.phase,
    r.result_table,r.previous_table,r.work_dir,r.created_at,COUNT(j.unit) completed_jobs
    FROM _modseqr_runs r LEFT JOIN _modseqr_jobs j USING(run_id) GROUP BY ALL ORDER BY r.created_at")
}

.mod_stale_descendants <- function(con, input) {
  if (!DBI::dbExistsTable(con, "_modseqr_runs")) {
    return(invisible(NULL))
  }
  todo <- input
  seen <- character()
  while (length(todo)) {
    name <- todo[1]
    todo <- todo[-1]
    if (name %in% seen) next
    seen <- c(seen, name)
    extra <- character()
    if (DBI::dbExistsTable(con, "_modseqr_dependencies")) {
      affected <- DBI::dbGetQuery(con, paste0("SELECT r.run_id,r.output_table FROM _modseqr_runs r JOIN _modseqr_dependencies d USING(run_id) WHERE d.input_table=", .mod_qs(con, name), " AND r.status='complete'"))
      extra <- affected$output_table
      if (nrow(affected)) DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET status='stale' WHERE run_id IN (", paste(.mod_qs(con, affected$run_id), collapse = ","), ")"))
    }
    kids <- DBI::dbGetQuery(con, paste0("SELECT output_table FROM _modseqr_runs WHERE input_table=", .mod_qs(con, name), " AND status='complete'"))$output_table
    DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET status='stale' WHERE input_table=", .mod_qs(con, name), " AND status='complete'"))
    if (DBI::dbExistsTable(con, "_modseqr_window_runs")) {
      windows <- DBI::dbGetQuery(con, paste0("SELECT output_table FROM _modseqr_window_runs WHERE input_table=", .mod_qs(con, name), " AND status='complete'"))$output_table
      DBI::dbExecute(con, paste0("UPDATE _modseqr_window_runs SET status='stale' WHERE input_table=", .mod_qs(con, name), " AND status='complete'"))
      kids <- c(kids, windows)
    }
    if (DBI::dbExistsTable(con, "_modseqr_cache_views")) extra <- c(extra, DBI::dbGetQuery(con, paste0("SELECT view_name FROM _modseqr_cache_views WHERE input_table=", .mod_qs(con, name)))$view_name)
    todo <- c(todo, kids, extra)
  }
}
