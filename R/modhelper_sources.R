.mod_ch3_types <- function() c(read_id = "VARCHAR", chrom = "VARCHAR", start = "BIGINT",
  end = "BIGINT", read_position = "BIGINT", query_kmer = "VARCHAR", call_code = "VARCHAR",
  read_length = "BIGINT", call_prob = "DOUBLE", base_qual = "BIGINT", flag = "BIGINT")

.mod_source_schema <- function(con, paths, batch_size = 32L) {
  batch_size <- .window_integer(batch_size, "batch_size")
  reference <- NULL
  homogeneous <- TRUE
  columns <- character()
  types <- list()
  read_position <- TRUE
  standard <- TRUE
  for (i in seq.int(1L, length(paths), by = batch_size)) {
    .mod_resource_guard()
    batch <- paths[i:min(length(paths), i + batch_size - 1L)]
    schema <- DBI::dbGetQuery(con, sprintf("SELECT * FROM parquet_schema([%s])",
                                         paste(.mod_qs(con, batch), collapse = ",")))
    for (path in batch) {
      one <- schema[schema$file_name == path, setdiff(names(schema), "file_name"), drop = FALSE]
      if (!nrow(one)) stop("Could not inspect source schema: ", path)
      rownames(one) <- NULL
      if (is.null(reference)) reference <- one
      else homogeneous <- homogeneous && identical(reference, one)
      # Skip nested children when identifying top-level Parquet fields.
      pending <- 0L
      top <- character()
      top_rows <- integer()
      if (nrow(one) > 1L) for (j in seq.int(2L, nrow(one))) {
        if (pending == 0L) {
          top <- c(top, one$name[j])
          top_rows <- c(top_rows, j)
        }
        else pending <- pending - 1L
        children <- one$num_children[j]
        if (!is.na(children)) pending <- pending + as.integer(children)
      }
      columns <- union(columns, top)
      field_types <- if ("duckdb_type" %in% names(one)) {
        setNames(one$duckdb_type[top_rows], top)
      } else {
        # Older supported DuckDB releases may omit logical DuckDB types from
        # parquet_schema(). Describe one file, never the whole cohort.
        described <- DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet(%s)", .mod_qs(con, path)))
        setNames(described$column_type, described$column_name)
      }
      for (name in top) {
        types[[name]] <- union(types[[name]], unname(field_types[name]))
      }
      read_position <- read_position && "read_position" %in% top
      expected <- .mod_ch3_types()
      if (!"read_position" %in% top) expected <- expected[names(expected) != "read_position"]
      actual <- unname(field_types[names(expected)])
      standard <- standard && identical(unname(expected), actual)
    }
  }
  list(columns = columns, types = types, has_read_position = read_position, homogeneous = homogeneous,
       standard_ch3 = standard)
}

.mod_ch3_reader_schema <- function(con, paths, schema) {
  if (!schema$standard_ch3) return("")
  types <- .mod_ch3_types()
  if (!schema$has_read_position) types <- types[names(types) != "read_position"]
  fields <- vapply(names(types), function(name) sprintf("%s:{name:%s,type:%s,default_value:NULL}",
    .mod_qs(con, name), .mod_qs(con, name), .mod_qs(con, types[[name]])), character(1))
  sql <- paste0("MAP {", paste(fields, collapse = ","), "}")
  # Name-keyed schemas work in current DuckDB; older engines can retain the
  # validated positional reader without requiring Parquet field IDs.
  supported <- tryCatch({
    DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet(%s,schema=%s) LIMIT 0",
                                .mod_qs(con, paths[1]), sql)); TRUE
  }, error = function(e) FALSE)
  if (supported) sql else ""
}

.mod_update_source_schema <- function(con, paths) {
  fields <- DBI::dbListFields(con, "_modseqr_source_settings")
  if (!"union_by_name" %in% fields) return(invisible(NULL))
  schema <- .mod_source_schema(con, paths)
  DBI::dbExecute(con, paste("UPDATE _modseqr_source_settings SET union_by_name=",
                           if (schema$homogeneous) "false" else "true"))
  if ("reader_schema" %in% fields) DBI::dbExecute(con,
    paste("UPDATE _modseqr_source_settings SET reader_schema=",
          .mod_qs(con, .mod_ch3_reader_schema(con, paths, schema))))
  invisible(NULL)
}

.mod_source_records <- function(paths, samples, checksum = TRUE) {
  paths <- normalizePath(paths, mustWork = TRUE)
  info <- file.info(paths)
  if (any(info$isdir) || anyDuplicated(paths)) stop("Source paths must identify distinct files.")
  hashes <- if (checksum) unname(tools::md5sum(paths)) else rep(NA_character_, length(paths))
  if (checksum && anyNA(hashes)) stop("Could not fingerprint every source file.")
  data.frame(path = paths, sample_name = samples, size = info$size, mtime = as.numeric(info$mtime), checksum = hashes)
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
    reader <- if ("reader_schema" %in% names(settings) && !is.na(settings$reader_schema) && nzchar(settings$reader_schema)) {
      paste0("schema=", settings$reader_schema)
    } else paste0("union_by_name=", if ("union_by_name" %in% names(settings) && identical(settings$union_by_name, FALSE)) "false" else "true")
    sprintf(
      "SELECT %s AS sample_name,%s FROM read_parquet(%s,%s) s %s",
      .mod_qs(con, sample), settings$projection, files, reader, settings$filter_sql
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
    if (anyNA(records$checksum)) stop("No stored checksum baseline. Create the database with checksum=TRUE for checksum verification.")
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
#' @param verify_checksum Re-read file contents to verify stored checksums. Requires
#'   a baseline recorded by make_mod_db(checksum=TRUE).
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
#'   If checksums were skipped at creation, TRUE is required and records a new baseline.
#' @return Invisibly, mod_db. No summaries are automatically recomputed.
#' @export
refresh_mod_sources <- function(mod_db, paths = NULL, accept_changes = FALSE) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (!DBI::dbExistsTable(con, "_modseqr_sources")) stop("This database does not use external sources.")
  old <- DBI::dbReadTable(con, "_modseqr_sources")
  if (anyNA(old$checksum) && !isTRUE(accept_changes)) {
    stop("No stored checksum baseline for verified relocation. Set accept_changes=TRUE to explicitly accept sources and record checksums.")
  }
  if (is.null(paths)) paths <- old$path
  if (length(paths) != nrow(old)) stop("Supply one path per source, in manifest order.")
  new <- .mod_source_records(paths, old$sample_name)
  changed <- anyNA(old$checksum) || any(new$checksum != old$checksum)
  if (changed && !isTRUE(accept_changes)) stop("Source contents differ. Set accept_changes=TRUE to accept and mark previous results stale.")
  if (changed) {
    # Recent DuckDB versions cache external file headers/data by path. An
    # explicitly accepted replacement must bypass those old cache entries.
    cache_setting <- DBI::dbGetQuery(con,
      "SELECT name FROM duckdb_settings() WHERE name='enable_external_file_cache'")
    if (nrow(cache_setting)) DBI::dbExecute(con, "SET enable_external_file_cache=false")
  }
  .mod_catalog(con)
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM _modseqr_sources")
    DBI::dbWriteTable(con, "_modseqr_sources", new, append = TRUE)
    .mod_update_source_schema(con, new$path)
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
