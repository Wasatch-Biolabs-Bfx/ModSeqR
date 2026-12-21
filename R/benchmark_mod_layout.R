#' Measure Parquet layout tradeoffs on a specified genomic slice
#' @param mod_db A mod_db object.
#' @param sample,chrom Sample and chromosome to probe.
#' @param start,end Half-open genomic slice for the layout comparison.
#' @param row_group_sizes Row-group targets to compare.
#' @param queries Number of evenly spaced selective interval queries per variant.
#' @param input_table Source calls or positions.
#' @details Writes chromosome/start-sorted Parquet variants on disk beside the
#' database, verifies interval counts, and measures elapsed write/query time and
#' file size. The operating-system cache is not flushed, so query times are warm
#' cache probes, not guaranteed cold-storage throughput. Probe files are removed.
#' @return Data frame of measured layout sizes, times and count validation.
#' @export
benchmark_mod_layout <- function(mod_db, sample, chrom, start, end, row_group_sizes = c(8192, 32768, 131072), queries = 10, input_table = "calls") {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (length(start) != 1 || length(end) != 1 || !is.finite(start) || !is.finite(end) || start < 0 || end <= start) stop("Specify a nonempty genomic slice.")
  sizes <- vapply(row_group_sizes, .window_integer, numeric(1), name = "row_group_sizes")
  if (any(sizes < 2048)) stop("Row-group sizes must be at least 2048.")
  queries <- .window_integer(queries, "queries", 1000)
  dir <- tempfile("layout-probe-", tmpdir = dirname(normalizePath(mod_db$db_file)))
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  source <- paste0("SELECT * FROM ", .mod_qi(con, input_table), " WHERE sample_name=", .mod_qs(con, sample), " AND chrom=", .mod_qs(con, chrom), " AND start>=", .window_num(start), " AND start<", .window_num(end))
  bounds <- seq(start, end, length.out = queries + 1)
  probe <- function(src) vapply(seq_len(queries), function(i) DBI::dbGetQuery(con, paste0("SELECT COUNT(*) n FROM (", src, ") s WHERE start>=", .window_num(bounds[i]), " AND start<", .window_num(bounds[i + 1])))$n, numeric(1))
  expected <- probe(source)
  result <- lapply(sizes, function(size) {
    .mod_resource_guard()
    file <- file.path(dir, paste0(size, ".parquet"))
    elapsed <- system.time(DBI::dbExecute(con, paste0("COPY (", source, " ORDER BY chrom,start) TO ", .mod_qs(con, file), " (FORMAT parquet,COMPRESSION zstd,ROW_GROUP_SIZE ", size, ")")))[["elapsed"]]
    query_time <- system.time(actual <- probe(paste0("SELECT * FROM read_parquet(", .mod_qs(con, file), ")")))[["elapsed"]]
    if (!identical(actual, expected)) stop("Parquet layout changed interval counts.")
    data.frame(row_group_size = size, rows = sum(actual), bytes = file.info(file)$size, write_seconds = elapsed, query_seconds = query_time, counts_match = TRUE)
  })
  do.call(rbind, result)
}
