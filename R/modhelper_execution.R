.mod_result <- function(mod_db, table) {
  con <- .get_con(mod_db)
  mod_db$current_table <- table
  fields <- DBI::dbListFields(con, table)
  mod_db$last_result <- DBI::dbGetQuery(con, paste(
    "SELECT", if ("sample_name" %in% fields) "sample_name,COUNT(*) n" else "COUNT(*) n",
    "FROM", .mod_qi(con, table), if ("sample_name" %in% fields) "GROUP BY sample_name ORDER BY sample_name" else ""
  ))
  invisible(mod_db)
}
.mod_register_dependencies <- function(con, id, inputs) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_dependencies (run_id VARCHAR,input_table VARCHAR,input_signature VARCHAR,PRIMARY KEY(run_id,input_table))")
  for (input in unique(inputs)) {
    DBI::dbExecute(con, paste0(
      "INSERT INTO _modseqr_dependencies VALUES (",
      .mod_qs(con, id), ",", .mod_qs(con, input), ",", .mod_qs(con, .mod_input_signature(con, input)), ") ON CONFLICT DO NOTHING"
    ))
  }
}
.mod_query <- function(mod_db, input_table, output_table, query, kind = "query", parameters = list(),
                       resume = TRUE, reuse = TRUE, overwrite = TRUE, dependencies = input_table) {
  con <- .get_con(mod_db)
  if (identical(output_table, "calls") && DBI::dbExistsTable(con, "_modseqr_sources")) stop("External calls is a source view; choose a named output for transformed calls.")
  sig <- .window_signature(lapply(unique(dependencies), function(x) list(x, .mod_input_signature(con, x))))
  run <- .mod_start_run(mod_db, kind, input_table, output_table, list(query = query, parameters = parameters, block_bp = .mod_block_bp()),
    resume = resume, reuse = reuse, overwrite = overwrite, signature = sig, allow_inplace = TRUE
  )
  if (!run$reused) {
    on.exit(.mod_fail_run(con, run), add = TRUE)
    .mod_register_dependencies(con, run$run_id, dependencies)
    fields <- DBI::dbListFields(con, input_table)
    genomic <- kind %in% c("filter", "trim", "region-candidates", "region-evidence") && all(c("chrom", "start") %in% fields)
    # Global window expressions must be evaluated once, not rescanned per block.
    if (kind == "filter" && grepl("OVER[[:space:]]*[(]", query, ignore.case = TRUE)) genomic <- FALSE
    chrom_only <- kind %in% c("collapse", "adaptive-regions") && "chrom" %in% fields
    if (genomic || chrom_only) {
      if (!DBI::dbExistsTable(con, run$result_table)) DBI::dbExecute(con, paste("CREATE TABLE", .mod_qi(con, run$result_table), "AS SELECT * FROM (", query, ") q LIMIT 0"))
      parts <- DBI::dbGetQuery(con, paste0("SELECT DISTINCT chrom::VARCHAR chrom", if (genomic) paste0(",FLOOR(start/", .mod_block_bp(), ") block") else "", " FROM ", .mod_qi(con, input_table), " ORDER BY ALL"))
      for (i in seq_len(nrow(parts))) {
        unit <- .window_signature(as.list(parts[i, ]))
        if (.mod_job_done(con, run$run_id, unit)) next
        clause <- paste("chrom IS NOT DISTINCT FROM", if (is.na(parts$chrom[i])) "NULL" else .mod_qs(con, parts$chrom[i]))
        if (genomic) clause <- paste0(clause, " AND ", if (is.na(parts$block[i])) "start IS NULL" else paste0("start>=", .window_num(parts$block[i] * .mod_block_bp()), " AND start<", .window_num((parts$block[i] + 1) * .mod_block_bp())))
        .mod_append_job(con, run, unit, paste("SELECT * FROM (", query, ") q WHERE", clause))
        message(kind, ": ", i, "/", nrow(parts), " blocks")
      }
    } else {
      if (!.mod_job_done(con, run$run_id, "query")) {
        DBI::dbWithTransaction(con, {
          DBI::dbExecute(con, paste("CREATE OR REPLACE TABLE", .mod_qi(con, run$result_table), "AS", query))
          .mod_job_finish(con, run$run_id, "query")
        })
      }
      .mod_batch_completed(run$run_id, "query")
    }
    .mod_publish(con, run)
  }
  .mod_result(mod_db, output_table)
}
# Read text annotations in DuckDB so a large annotation file never enters R.
.mod_annotation <- function(mod_db, reference, required = c("chrom", "start", "end"), header = "auto") {
  con <- .get_con(mod_db)
  if (DBI::dbExistsTable(con, reference)) {
    name <- reference
  } else {
    path <- normalizePath(reference, mustWork = TRUE)
    name <- paste0("cache_annotation_", .mod_key(con, list(unname(tools::md5sum(path)), header)))
    if (!DBI::dbExistsTable(con, name)) {
      parquet <- grepl("\\.(parquet|ch3)$", path, ignore.case = TRUE)
      source <- if (parquet) {
        paste0("read_parquet(", .mod_qs(con, path), ")")
      } else {
        paste0("read_csv(", .mod_qs(con, path), ",header=", if (header == "auto") "true" else tolower(as.character(header)), ",auto_detect=true)")
      }
      fields <- names(DBI::dbGetQuery(con, paste("SELECT * FROM", source, "LIMIT 0")))
      if (!all(c("chrom", "start", "end") %in% fields) && !parquet) {
        source <- paste0("read_csv(", .mod_qs(con, path), ",header=false,auto_detect=true)")
        fields <- names(DBI::dbGetQuery(con, paste("SELECT * FROM", source, "LIMIT 0")))
        if (length(fields) < 3) stop("Annotation needs chrom, start and end columns.")
        projections <- paste0(.mod_qi(con, fields[1:3]), " AS ", .mod_qi(con, c("chrom", "start", "end")))
        if (length(fields) > 3) projections <- c(projections, paste0(.mod_qi(con, fields[4]), " AS region_name"))
        source <- paste0("(SELECT ", paste(projections, collapse = ","), " FROM ", source, ")")
      }
      DBI::dbExecute(con, paste("CREATE TABLE", .mod_qi(con, name), "AS SELECT * FROM", source))
    }
  }
  .modhelper_check_cols(con, name, required)
  invalid <- DBI::dbGetQuery(con, paste(
    "SELECT COUNT(*) n FROM", .mod_qi(con, name),
    'WHERE chrom IS NULL OR chrom::VARCHAR=\'\' OR TRY_CAST(start AS DOUBLE) IS NULL OR TRY_CAST("end" AS DOUBLE) IS NULL OR NOT isfinite(TRY_CAST(start AS DOUBLE)) OR NOT isfinite(TRY_CAST("end" AS DOUBLE)) OR start<0 OR "end"<=start OR start<>FLOOR(start) OR "end"<>FLOOR("end")'
  ))$n
  if (invalid) stop("Annotation has invalid half-open coordinates.")
  name
}
.mod_read_layout <- function(mod_db, input_table, buckets = NULL) {
  con <- .get_con(mod_db)
  signature <- .mod_input_signature(con, input_table)
  fields <- intersect(c("sample_name", "read_id", "chrom", "start", "end", "read_length", "call_code", "query_kmer", "read_position", "flag"), DBI::dbListFields(con, input_table))
  .modhelper_check_cols(con, input_table, c("sample_name", "read_id", "chrom", "start", "call_code"))
  if (DBI::dbGetQuery(con, paste("SELECT COUNT(*) n FROM", .mod_qi(con, input_table), "WHERE sample_name IS NULL OR read_id IS NULL"))$n > 0) stop("Read processing requires nonmissing sample_name and read_id.")
  key <- .mod_key(con, list(input_table, signature, fields, buckets))
  relative <- file.path(paste0(basename(mod_db$db_file), ".layouts"), key)
  directory <- file.path(dirname(normalizePath(mod_db$db_file)), relative)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_layouts (layout_id VARCHAR PRIMARY KEY,input_table VARCHAR,signature VARCHAR,relative_path VARCHAR)")
  samples <- DBI::dbGetQuery(con, paste("SELECT sample_name::VARCHAR sample_name,approx_count_distinct(read_id) n FROM", .mod_qi(con, input_table), "WHERE sample_name IS NOT NULL GROUP BY sample_name ORDER BY sample_name"))
  DBI::dbExecute(con, "SET partitioned_write_max_open_files=8")
  for (i in seq_len(nrow(samples))) {
    id <- .mod_key(con, samples$sample_name[i])
    dest <- file.path(directory, id)
    marker <- file.path(directory, paste0(id, ".complete"))
    if (file.exists(marker)) next
    n <- if (is.null(buckets)) max(1, ceiling(samples$n[i] / max(1, .mod_buffer_rows(32) / 2))) else .window_integer(buckets, "read_buckets", 65536)
    unlink(dest, recursive = TRUE)
    message("Preparing read layout: ", samples$sample_name[i])
    .mod_resource_guard()
    DBI::dbExecute(con, sprintf(
      "COPY (SELECT %s,hash(read_id)%%%s AS _bucket FROM %s WHERE sample_name=%s)
      TO %s (FORMAT parquet,PARTITION_BY(_bucket),WRITE_PARTITION_COLUMNS true,ROW_GROUP_SIZE 32768)",
      paste(.mod_qi(con, fields), collapse = ","), .window_num(n), .mod_qi(con, input_table), .mod_qs(con, samples$sample_name[i]), .mod_qs(con, dest)
    ))
    writeLines(signature, marker)
  }
  DBI::dbExecute(con, paste0(
    "INSERT INTO _modseqr_layouts VALUES (", .mod_qs(con, key), ",", .mod_qs(con, input_table), ",",
    .mod_qs(con, signature), ",", .mod_qs(con, relative), ") ON CONFLICT DO NOTHING"
  ))
  files <- list.files(directory, pattern = "\\.parquet$", recursive = TRUE, full.names = TRUE)
  groups <- split(files, dirname(files))
  lapply(groups, function(f) paste0("read_parquet([", paste(.mod_qs(con, f), collapse = ","), "],hive_partitioning=false)"))
}
.mod_append_job <- function(con, run, unit, query) {
  .mod_resource_guard()
  DBI::dbWithTransaction(con, {
    exists <- DBI::dbExistsTable(con, run$result_table)
    DBI::dbExecute(con, paste(if (exists) "INSERT INTO" else "CREATE TABLE", .mod_qi(con, run$result_table), if (!exists) "AS" else "", query))
    .mod_job_finish(con, run$run_id, unit)
  })
  .mod_batch_completed(run$run_id, unit)
  message(run$kind, ": partition committed")
}
