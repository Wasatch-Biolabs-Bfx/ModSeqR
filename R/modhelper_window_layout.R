# A reusable narrow Parquet layout avoids repeated cohort scans when sample
# labels share the prefixes retained by string zonemaps. Inputs stay unchanged.
.mod_window_layout <- function(mod_db, input_table, src, signature, fields, samples) {
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  samples <- sort(unique(as.character(samples)))
  key <- .mod_key(con, list("window-layout-v1", input_table, src, signature, fields, samples))
  relative <- file.path(paste0(basename(mod_db$db_file), ".layouts"), key)
  directory <- file.path(dirname(normalizePath(mod_db$db_file)), relative)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_layouts (layout_id VARCHAR PRIMARY KEY,input_table VARCHAR,signature VARCHAR,relative_path VARCHAR)")
  # Register unfinished layouts too: failed work remains owned and prunable.
  DBI::dbExecute(con, paste0("INSERT INTO _modseqr_layouts VALUES (", qs(key), ",", qs(input_table), ",",
    qs(signature), ",", qs(relative), ") ON CONFLICT DO NOTHING"))
  map <- paste0("_modseqr_layout_samples_", key)
  DBI::dbWriteTable(con, map, data.frame(sample_name = samples, sample_id = seq_along(samples)), overwrite = TRUE)
  on.exit(try(DBI::dbRemoveTable(con, map), silent = TRUE), add = TRUE)
  settings <- DBI::dbGetQuery(con, "SELECT current_setting('partitioned_write_max_open_files') AS files,current_setting('threads') AS threads")
  DBI::dbExecute(con, "SET partitioned_write_max_open_files=8")
  on.exit(try(DBI::dbExecute(con, paste("SET partitioned_write_max_open_files=", settings$files)), silent = TRUE), add = TRUE)
  # Bound writer fan-out from row width, thread count and the engine allowance.
  # Persist chunk ownership; lower-memory retries subdivide only the writers.
  chrom_bytes <- DBI::dbGetQuery(con, paste0("SELECT COALESCE(MAX(octet_length(encode(chrom::VARCHAR))),0) n FROM (", src, ") s"))$n
  row_bytes <- 8 * length(fields) + max(nchar(enc2utf8(samples), type = "bytes")) + chrom_bytes + 64
  writer_size <- max(1, min(32, floor(.mod_engine_bytes(con) / (8 * 32768 * row_bytes * settings$threads))))
  config_file <- file.path(directory, "chunks.rds")
  if (file.exists(config_file)) {
    chunk_size <- readRDS(config_file)
  } else {
    chunk_size <- writer_size
    pending <- paste0(config_file, ".partial")
    saveRDS(chunk_size, pending)
    if (!file.rename(pending, config_file)) stop("Could not publish window layout configuration.")
  }
  if (length(chunk_size) != 1L || !is.finite(chunk_size) || chunk_size < 1 || chunk_size > 32 || chunk_size != floor(chunk_size)) stop("Invalid window layout chunk configuration.")
  result <- setNames(vector("list", length(samples)), samples)
  for (lo in seq(1, length(samples), by = chunk_size)) {
    ids <- seq(lo, min(length(samples), lo + chunk_size - 1))
    name <- paste0("chunk_", lo)
    dest <- file.path(directory, name)
    marker <- file.path(directory, paste0(name, ".rds"))
    manifest <- if (file.exists(marker)) tryCatch(readRDS(marker), error = function(e) NULL) else NULL
    valid <- is.data.frame(manifest) && all(c("file", "sample_id", "size", "mtime") %in% names(manifest)) && nrow(manifest) > 0
    if (valid) {
      info <- file.info(file.path(directory, manifest$file))
      valid <- all(!is.na(info$size) & info$size == manifest$size & as.numeric(info$mtime) == manifest$mtime) && setequal(manifest$sample_id, ids)
    }
    if (!valid) {
      .mod_resource_guard()
      message("Preparing window layout: samples ", lo, "-", max(ids), "/", length(samples))
      partial <- paste0(dest, ".partial")
      unlink(partial, recursive = TRUE)
      # A smaller engine on restart can split an unfinished ownership chunk
      # into smaller writer groups without changing completed chunk markers.
      for (offset in seq(1, length(ids), by = writer_size)) {
        write_ids <- ids[seq(offset, min(length(ids), offset + writer_size - 1))]
        target <- file.path(partial, paste0("writer_", min(write_ids)))
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        query <- sprintf("SELECT %s,m.sample_id AS _sample_id FROM (%s) s JOIN %s m ON s.sample_name::VARCHAR=m.sample_name
          WHERE m.sample_id BETWEEN %s AND %s", paste(paste0("s.", qi(fields)), collapse = ","), src, qi(map), min(write_ids), max(write_ids))
        DBI::dbExecute(con, paste0("COPY (", query, ") TO ", qs(target),
          " (FORMAT parquet,COMPRESSION zstd,PARTITION_BY(_sample_id),WRITE_PARTITION_COLUMNS true,ROW_GROUP_SIZE 32768)"))
      }
      files <- list.files(partial, pattern = "\\.parquet$", recursive = TRUE, full.names = TRUE)
      sample_ids <- as.integer(sub("^_sample_id=", "", basename(dirname(files))))
      if (!setequal(sample_ids, ids)) stop("Incomplete window layout partition output.")
      relative_files <- substring(files, nchar(partial) + 2L)
      unlink(dest, recursive = TRUE)
      if (!file.rename(partial, dest)) stop("Could not publish window layout files.")
      info <- file.info(file.path(dest, relative_files))
      manifest <- data.frame(file = file.path(name, relative_files), sample_id = sample_ids,
        size = info$size, mtime = as.numeric(info$mtime))
      pending <- paste0(marker, ".partial")
      saveRDS(manifest, pending)
      if (file.exists(marker)) unlink(marker)
      if (!file.rename(pending, marker)) stop("Could not publish window layout manifest.")
      .mod_batch_completed(key, name)
    }
    for (id in ids) {
      files <- file.path(directory, manifest$file[manifest$sample_id == id])
      result[[id]] <- paste0("SELECT ", paste(qi(fields), collapse = ","), " FROM read_parquet([",
        paste(qs(files), collapse = ","), "],hive_partitioning=false)")
    }
  }
  result
}
