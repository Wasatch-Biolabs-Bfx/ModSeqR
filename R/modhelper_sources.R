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
  branches <- .mod_source_queries(con, records, settings)
  query <- paste(branches, collapse = " UNION ALL ")
  DBI::dbExecute(con, paste("CREATE OR REPLACE VIEW calls AS", query))
  DBI::dbExecute(con, "ALTER TABLE _modseqr_source_settings ADD COLUMN IF NOT EXISTS view_sql VARCHAR")
  definition <- DBI::dbGetQuery(con, "SELECT sql FROM duckdb_views() WHERE view_name='calls' AND schema_name='main' AND database_name=current_database()")$sql
  DBI::dbExecute(con, paste("UPDATE _modseqr_source_settings SET view_sql=", .mod_qs(con, definition)))
}
.mod_source_queries <- function(con, records, settings) {
  # Constant sample labels let DuckDB prune unrelated UNION branches before
  # scanning Parquet, even when a cohort has hundreds of source files.
  vapply(unique(records$sample_name), function(sample) {
    files <- paste0("[", paste(.mod_qs(con, records$path[records$sample_name == sample]), collapse = ","), "]")
    sprintf(
      "SELECT %s AS sample_name,%s FROM read_parquet(%s,union_by_name=true) s %s",
      .mod_qs(con, sample), settings$projection, files, settings$filter_sql
    )
  }, character(1))
}

# Resolve a canonical immutable external source once, then prepare each sample
# directly. UNION pruning avoids file reads but still binds every cohort branch.
.mod_sample_source_queries <- function(con, input_table) {
  if (!identical(input_table, "calls") || !DBI::dbExistsTable(con, "_modseqr_sources")) return(NULL)
  settings <- DBI::dbReadTable(con, "_modseqr_source_settings")
  if (settings$storage != "external" || !.mod_canonical_sources(con)) return(NULL)
  .mod_assert_sources(con)
  .mod_source_queries(con, DBI::dbReadTable(con, "_modseqr_sources"), settings)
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
  length(definition) == 1 && .mod_same_source_view(definition, settings$view_sql)
}

# DuckDB can rebalance a UNION ALL tree when a database is reopened. Compare
# the ordered SELECT leaves, retaining every character inside each leaf. Only
# redundant outer parentheses and associative UNION ALL grouping are ignored;
# changes to filters, projections, literals or other set operations still cause
# the caller to use a full-content fingerprint. Unsupported syntax fails closed.
.mod_source_view_comparison_cache <- new.env(parent = emptyenv())
.mod_same_source_view <- function(actual, expected) {
  if (length(actual) != 1L || length(expected) != 1L || anyNA(c(actual, expected))) return(FALSE)
  if (identical(actual, expected)) return(TRUE)
  prefix <- "CREATE VIEW calls AS "
  if (!startsWith(actual, prefix) || !startsWith(expected, prefix)) return(FALSE)
  # Repeated sample caches need not reparse the same large cohort definition.
  # Keep just one exact pair; any edit to either definition invalidates it.
  cache <- .mod_source_view_comparison_cache
  if (identical(actual, cache$actual) && identical(expected, cache$expected)) return(cache$result)
  a <- .mod_union_all_leaves(substring(actual, nchar(prefix) + 1L))
  b <- .mod_union_all_leaves(substring(expected, nchar(prefix) + 1L))
  cache$actual <- actual
  cache$expected <- expected
  cache$result <- !is.null(a) && !is.null(b) && identical(a, b)
  cache$result
}

.mod_union_all_leaves <- function(sql) {
  sql <- trimws(sub(";[[:space:]]*$", "", sql))
  walk <- function(s) {
    s <- trimws(s)
    x <- utf8ToInt(s)
    n <- length(x)
    if (!n) return(NULL)
    depth <- 0L
    quote <- 0L
    outer_end <- NA_integer_
    unions <- integer()
    keyword <- utf8ToInt("UNION ALL")
    i <- 1L
    while (i <= n) {
      ch <- x[i]
      next_ch <- if (i < n) x[i + 1L] else 0L
      if (quote != 0L) {
        # Backslash-escaped literals need a dialect-aware parser; fall back.
        if (ch == 92L) return(NULL)
        if (ch == quote) {
          if (next_ch == quote) { i <- i + 2L; next }
          quote <- 0L
        }
      } else if (ch %in% c(39L, 34L)) {
        quote <- ch
      } else if ((ch == 45L && next_ch == 45L) || (ch == 47L && next_ch == 42L)) {
        return(NULL)
      } else if (ch == 40L) {
        depth <- depth + 1L
      } else if (ch == 41L) {
        depth <- depth - 1L
        if (depth < 0L) return(NULL)
        if (depth == 0L && is.na(outer_end)) outer_end <- i
      } else if (depth == 0L && ch == 85L && i + 8L <= n &&
        identical(x[i:(i + 8L)], keyword)) {
        before <- if (i > 1L) x[i - 1L] else 0L
        after <- if (i + 9L <= n) x[i + 9L] else 0L
        boundary <- c(0L, 9L, 10L, 13L, 32L, 40L, 41L)
        if (before %in% boundary && after %in% boundary) {
          unions <- c(unions, i)
          i <- i + 8L
        }
      }
      i <- i + 1L
    }
    if (quote != 0L || depth != 0L) return(NULL)
    if (x[1L] == 40L && identical(outer_end, n)) {
      return(walk(substr(s, 2L, n - 1L)))
    }
    if (!length(unions)) {
      if (!startsWith(s, "SELECT ")) return(NULL)
      return(s)
    }
    starts <- c(1L, unions + 9L)
    ends <- c(unions - 1L, n)
    leaves <- lapply(seq_along(starts), function(j) walk(substr(s, starts[j], ends[j])))
    if (any(vapply(leaves, is.null, logical(1)))) return(NULL)
    unlist(leaves, use.names = FALSE)
  }
  walk(sql)
}
