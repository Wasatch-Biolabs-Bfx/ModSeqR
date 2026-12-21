# Session-wide admission accounting; workers share the parent's runtime allowance.
.mod_resources <- new.env(parent = emptyenv())
.mod_resources$config <- NULL
.mod_effective_ram <- function() {
  physical <- .mod_memory_bytes(.auto_duckdb_resource_caps(1)$memory_limit)
  limits <- physical
  for (path in c("/sys/fs/cgroup/memory.max", "/sys/fs/cgroup/memory/memory.limit_in_bytes")) {
    if (file.exists(path)) limits <- c(limits, suppressWarnings(as.numeric(readLines(path, n = 1, warn = FALSE))))
  }
  slurm <- suppressWarnings(as.numeric(Sys.getenv("SLURM_MEM_PER_NODE", ""))) * 1024^2
  cpu_mem <- suppressWarnings(as.numeric(Sys.getenv("SLURM_MEM_PER_CPU", ""))) * 1024^2
  cpus <- suppressWarnings(as.numeric(Sys.getenv("SLURM_CPUS_PER_TASK", "")))
  limits <- c(limits, slurm, cpu_mem * cpus)
  min(limits[is.finite(limits) & limits > 0])
}
.mod_resource_config <- function() {
  if (is.null(.mod_resources$config)) {
    .mod_resources$config <- list(
      total_bytes = .mod_effective_ram() * .75, engine_fraction = 2 / 3,
      r_mb = .mod_auto_r_mb(.mod_effective_ram() * .75, 2 / 3),
      block_bp = 10000000, spill_limit = "100GB", root_pid = Sys.getpid()
    )
  }
  .mod_resources$config
}
#' Configure the shared ModSeqR resource allowance
#' @param total_memory Total allowance for this R process and its workers, e.g. "18GB".
#' @param engine_fraction Fraction reserved collectively for open DuckDB engines.
#' @param r_mb Planning allowance in MB for numerical/collection work, including
#'   temporary copies. NULL uses half the non-engine allowance, capped at 1 GB.
#' @param block_bp Maximum genomic span per preparation block.
#' @param spill_limit Per-engine scratch-file quota, e.g. "100GB".
#' @details Admission budgets span connections in this R session. Runtime RSS checks
#' run at batch boundaries and include child processes; this is not an OS hard limit.
#' Independent R sessions need scheduler/container limits for system-wide enforcement.
#' @return The effective configuration invisibly.
#' @export
configure_mod_resources <- function(total_memory = NULL, engine_fraction = 2 / 3, r_mb = NULL,
                                    block_bp = 10000000, spill_limit = "100GB") {
  total <- if (is.null(total_memory)) .mod_effective_ram() * .75 else .mod_memory_bytes(total_memory)
  if (length(engine_fraction) != 1 || !is.finite(engine_fraction) || engine_fraction <= 0 || engine_fraction >= 1) {
    stop("engine_fraction must lie between zero and one.")
  }
  r_mb <- if (is.null(r_mb)) .mod_auto_r_mb(total, engine_fraction) else .window_integer(r_mb, "r_mb")
  if (r_mb * 1e6 > total * (1 - engine_fraction)) stop("r_mb exceeds the non-engine memory allowance.")
  block_bp <- .window_integer(block_bp, "block_bp")
  .mod_memory_bytes(spill_limit)
  .mod_resources$config <- list(
    total_bytes = total, engine_fraction = engine_fraction, r_mb = r_mb,
    block_bp = block_bp, spill_limit = spill_limit, root_pid = Sys.getpid()
  )
  .mod_resources$last_check <- NULL
  .mod_resources$batch_plans <- list()
  .mod_rebalance_engines()
  invisible(.mod_resource_config())
}
.mod_rebalance_engines <- function() {
  entries <- as.list(.active_connections)
  live <- vapply(entries, function(e) !is.null(e$con) && DBI::dbIsValid(e$con), logical(1))
  entries <- entries[live]
  if (!length(entries)) {
    return(invisible(NULL))
  }
  cfg <- .mod_resource_config()
  allowance <- cfg$total_bytes * cfg$engine_fraction / length(entries)
  if (allowance < 32e6) stop("Too many open engines for the configured total memory allowance.")
  for (e in entries) {
    requested <- e$requested_bytes %||% allowance
    DBI::dbExecute(e$con, paste("SET memory_limit=", .mod_qs(e$con, paste0(floor(min(requested, allowance) / 1e6), "MB"))))
    DBI::dbExecute(e$con, paste("SET max_temp_directory_size=", .mod_qs(e$con, cfg$spill_limit)))
    DBI::dbExecute(e$con, paste("SET checkpoint_threshold=", .mod_qs(e$con,
      paste0(max(16, min(256, floor(min(requested, allowance) / 16e6))), "MB"))))
  }
}
.mod_tree_rss <- function() {
  if (.Platform$OS.type != "unix") {
    return(NA_real_)
  }
  lines <- tryCatch(suppressWarnings(system2("ps", c("-axo", "pid=,ppid=,rss="), stdout = TRUE, stderr = FALSE)), error = function(e) character())
  if (!length(lines)) {
    return(NA_real_)
  }
  d <- tryCatch(utils::read.table(text = lines, col.names = c("pid", "ppid", "rss")), error = function(e) NULL)
  if (is.null(d)) {
    return(NA_real_)
  }
  cfg <- .mod_resource_config()
  .mod_process_rss(d, cfg$root_pid, cfg$worker_pids %||% integer())
}
.mod_process_rss <- function(d, root_pid, worker_pids = integer()) {
  # PSOCK workers can be reparented to PID 1. Their registered identities must
  # remain in the accounting set even when the OS process tree loses the link.
  ids <- unique(c(root_pid, worker_pids))
  repeat {
    next_ids <- union(ids, d$pid[d$ppid %in% ids])
    if (length(next_ids) == length(ids)) break
    ids <- next_ids
  }
  sum(d$rss[d$pid %in% ids]) * 1024
}
.mod_resource_guard <- function() {
  now <- as.numeric(Sys.time())
  if (!is.null(.mod_resources$last_check) && now - .mod_resources$last_check < 1) {
    return(invisible(NULL))
  }
  .mod_resources$last_check <- now
  rss <- .mod_tree_rss()
  budget <- .mod_resource_config()$total_bytes
  if (is.finite(rss) && rss > budget) stop("ModSeqR process/worker memory exceeds the configured total allowance. Completed jobs are retained; reduce concurrency/batch size or increase the allowance.")
  invisible(rss)
}
.mod_block_bp <- function() .mod_resource_config()$block_bp
.mod_buffer_rows <- function(columns = 16) max(1, floor(.mod_resource_config()$r_mb * 1e6 / (8 * columns * 4)))
#' Inspect shared resource settings and current process memory
#' @return A list with configuration, current aggregate RSS (including registered
#'   parallel workers on Unix), live engine settings, the native QC matrix backend,
#'   and the most recently calculated batch plan for each operation.
#' @export
get_mod_resources <- function() {
  entries <- as.list(.active_connections)
  engines <- lapply(entries, function(e) {
    if (DBI::dbIsValid(e$con)) {
      DBI::dbGetQuery(
        e$con,
        "SELECT current_setting('memory_limit') memory_limit,current_setting('max_temp_directory_size') spill_limit"
      )
    } else {
      NULL
    }
  })
  list(config = .mod_resource_config(), rss_bytes = .mod_tree_rss(), engines = engines,
       matrix_backend = qc_matrix_backend_cpp(),
       batch_plans = .mod_resources$batch_plans %||% list())
}

.mod_auto_r_mb <- function(total, engine_fraction) {
  max(1, floor(min(1024, total * (1 - engine_fraction) / 2e6)))
}

# A row in a Parquet file is not the working set: account for live input,
# output, index and temporary vectors. Numeric pipelines have fixed widths;
# generic R callbacks also reserve space for strings and multiple copies.
.mod_batch_plan <- function(operation, rows_per_locus = 1, row_bytes = 96,
                            locus_bytes = 256, reserve = 0, memory_mb = NULL,
                            maximum = NULL) {
  memory_mb <- min(memory_mb %||% .mod_resource_config()$r_mb, .mod_resource_config()$r_mb)
  budget <- memory_mb * 1e6
  per_locus <- rows_per_locus * row_bytes + locus_bytes
  if (!is.finite(per_locus) || per_locus <= 0 || budget < reserve + per_locus) {
    stop("Insufficient R buffer memory for one complete locus in ", operation,
         ". Increase r_mb or reduce the selected sample count.")
  }
  loci <- min(1e6, floor((budget - reserve) / per_locus), maximum %||% Inf)
  plan <- list(operation = operation, budget_bytes = budget, rows_per_locus = rows_per_locus,
    bytes_per_row = row_bytes, bytes_per_locus = locus_bytes, reserve_bytes = reserve,
    loci_per_batch = loci, estimated_peak_bytes = reserve + loci * per_locus)
  plans <- .mod_resources$batch_plans %||% list()
  plans[[operation]] <- plan
  .mod_resources$batch_plans <- plans
  plan
}

.mod_engine_bytes <- function(con) {
  .mod_memory_bytes(DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS value")$value)
}

.mod_row_bytes <- function(data, con = NULL, source = NULL) {
  # Count each sampled string as distinct, even when R interns repeated sample
  # names. This is conservative for the normal fixed-schema count tables.
  widths <- vapply(data, function(x) {
    if (is.character(x)) 72 + max(c(0, nchar(x, type = "bytes", allowNA = TRUE)), na.rm = TRUE)
    else if (is.list(x)) max(8, as.numeric(object.size(x)) / max(1, length(x)))
    else 8
  }, numeric(1))
  strings <- names(data)[vapply(data, is.character, logical(1))]
  if (length(strings) && !is.null(con) && !is.null(source)) {
    expressions <- paste0("COALESCE(MAX(OCTET_LENGTH(encode(", .mod_qi(con, strings), "))),0)",
      " AS c", seq_along(strings))
    longest <- DBI::dbGetQuery(con, paste("SELECT", paste(expressions, collapse = ","), "FROM", source))
    widths[strings] <- 72 + as.numeric(longest[1, ])
  }
  sum(widths)
}

# Exact row-count bound from fixed spatial tiles. Any interval of length L
# touches at most ceil(L/tile)+1 tiles. This handles local density spikes rather
# than assuming that a chromosome's mean CpG density bounds its working set.
.mod_window_batch_size <- function(con, source, width, step, metrics) {
  tile <- 10000
  peak <- DBI::dbGetQuery(con, paste0("SELECT COALESCE(MAX(n),0) n FROM (SELECT COUNT(*) n FROM ",
    source, " GROUP BY FLOOR(start/", tile, ")) t"))$n
  budget <- .mod_engine_bytes(con) / 4
  position_bytes <- 8 * (metrics + 1) * 6
  window_bytes <- 8 * (metrics + 4) * 6
  reserve <- peak * position_bytes * (2 + ceiling(width / tile))
  per_window <- window_bytes + peak * position_bytes * step / tile
  size <- max(1, min(1e6, floor(.mod_block_bp() / step), floor((budget - reserve) / per_window)))
  plans <- .mod_resources$batch_plans %||% list()
  plans$windows <- list(operation = "windows", budget_bytes = budget, peak_rows_per_tile = peak,
    tile_bp = tile, bytes_per_position = position_bytes, bytes_per_window = window_bytes,
    windows_per_batch = size, estimated_peak_bytes = reserve + size * per_window,
    spill_possible = reserve + size * per_window > budget)
  .mod_resources$batch_plans <- plans
  size
}

.mod_register_engine <- function(con, key, cfg) {
  assign(key, list(con = con, requested_bytes = .mod_memory_bytes(cfg$memory_limit)), envir = .active_connections)
  tryCatch(.mod_rebalance_engines(), error = function(e) {
    rm(list = key, envir = .active_connections)
    DBI::dbDisconnect(con, shutdown = TRUE)
    stop(e)
  })
  invisible(NULL)
}
.mod_release_engine <- function(key) {
  if (exists(key, envir = .active_connections, inherits = FALSE)) rm(list = key, envir = .active_connections)
  .mod_rebalance_engines()
}
