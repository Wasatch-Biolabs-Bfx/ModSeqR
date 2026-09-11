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
      total_bytes = .mod_effective_ram() * .75, engine_fraction = 2 / 3, r_mb = 256,
      block_bp = 100000, spill_limit = "100GB", root_pid = Sys.getpid()
    )
  }
  .mod_resources$config
}
#' Configure the shared ModSeqR resource allowance
#' @param total_memory Total allowance for this R process and its workers, e.g. "18GB".
#' @param engine_fraction Fraction reserved collectively for open DuckDB engines.
#' @param r_mb Planning allowance in MB for one numerical/collection buffer.
#' @param block_bp Maximum genomic span per preparation block.
#' @param spill_limit Per-engine scratch-file quota, e.g. "100GB".
#' @details Admission budgets span connections in this R session. Runtime RSS checks
#' run at batch boundaries and include child processes; this is not an OS hard limit.
#' Independent R sessions need scheduler/container limits for system-wide enforcement.
#' @return The effective configuration invisibly.
#' @export
configure_mod_resources <- function(total_memory = NULL, engine_fraction = 2 / 3, r_mb = 256,
                                    block_bp = 100000, spill_limit = "100GB") {
  total <- if (is.null(total_memory)) .mod_effective_ram() * .75 else .mod_memory_bytes(total_memory)
  if (length(engine_fraction) != 1 || !is.finite(engine_fraction) || engine_fraction <= 0 || engine_fraction >= 1) {
    stop("engine_fraction must lie between zero and one.")
  }
  r_mb <- .window_integer(r_mb, "r_mb")
  block_bp <- .window_integer(block_bp, "block_bp")
  .mod_memory_bytes(spill_limit)
  .mod_resources$config <- list(
    total_bytes = total, engine_fraction = engine_fraction, r_mb = r_mb,
    block_bp = block_bp, spill_limit = spill_limit, root_pid = Sys.getpid()
  )
  .mod_resources$last_check <- NULL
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
  ids <- .mod_resource_config()$root_pid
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
#' @return A list with configuration, current aggregate RSS and live engine settings.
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
  list(config = .mod_resource_config(), rss_bytes = .mod_tree_rss(), engines = engines)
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
