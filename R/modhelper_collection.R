.mod_collect_query <- function(con, query, max_rows = 100000, memory_mb = NULL, allow_large = FALSE) {
  memory_mb <- memory_mb %||% .mod_resource_config()$r_mb
  if (length(memory_mb) != 1 || !is.finite(memory_mb) || memory_mb <= 0) stop("memory_mb must be positive.")
  if (!is.null(max_rows)) {
    max_rows <- .window_integer(max_rows, "max_rows")
    n <- DBI::dbGetQuery(con, paste0("SELECT COUNT(*) n FROM (SELECT * FROM (", query, ") s LIMIT ", .window_num(max_rows + 1), ") b"))$n
    if (n > max_rows) message("Returning at most ", max_rows, " rows. Use lazy access or iterate_mod_table() to process the full result.")
  }
  if (!is.null(max_rows)) query <- paste0("SELECT * FROM (", query, ") bounded LIMIT ", .window_num(.window_integer(max_rows, "max_rows")))
  if (!allow_large) {
    schema <- DBI::dbGetQuery(con, paste0("SELECT * FROM (", query, ") s LIMIT 0"))
    if (any(vapply(schema, is.list, logical(1)))) stop("Nested columns require lazy access or explicit allow_large=TRUE.")
    strings <- names(schema)[vapply(schema, function(x) is.character(x) || is.factor(x), logical(1))]
    per_row <- paste0(64 * max(1, ncol(schema)), if (length(strings)) paste0("+", paste0("COALESCE(LENGTH(CAST(", .mod_qi(con, strings), " AS VARCHAR)),0)*4", collapse = "+")) else "")
    bytes <- DBI::dbGetQuery(con, paste0("SELECT COALESCE(SUM(", per_row, "),0) estimated FROM (", query, ") s"))$estimated
    if (bytes > memory_mb * 1e6) stop("Collection exceeds the R buffer allowance. Select fewer columns/rows, use lazy mode or iterate_mod_table(), or explicitly set allow_large=TRUE.")
    .mod_resource_guard()
  }
  tibble::as_tibble(DBI::dbGetQuery(con, query))
}
#' Iterate through a projected table without retaining all rows
#' @param mod_db A mod_db object.
#' @param table_name Input relation.
#' @param FUN Function called with each data frame. Its return value is discarded.
#' @param batch_rows Maximum rows per callback.
#' @param columns Optional column names.
#' @param filter Optional function transforming a lazy input table.
#' @details The callback must not execute SQL on the same connection while its
#' cursor is open. It owns any objects it retains. A batch is also checked against
#' the configured R buffer allowance after fetching.
#' @return Number of processed rows invisibly.
#' @export
iterate_mod_table <- function(mod_db, table_name, FUN, batch_rows = 10000, columns = NULL, filter = NULL) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  batch_rows <- .window_integer(batch_rows, "batch_rows")
  input <- get_mod_table(mod_db, table_name, columns = columns, filter = filter, mode = "lazy")
  query <- as.character(dbplyr::sql_render(input))
  schema <- DBI::dbGetQuery(con, paste0("SELECT * FROM (", query, ") s LIMIT 0"))
  if (any(vapply(schema, is.list, logical(1)))) stop("Nested columns require a custom lazy query before iteration.")
  strings <- names(schema)[vapply(schema, is.character, logical(1))]
  size <- paste0(64 * max(1, ncol(schema)), if (length(strings)) paste0("+", paste0("COALESCE(LENGTH(", .mod_qi(con, strings), "),0)*4", collapse = "+")) else "")
  largest <- DBI::dbGetQuery(con, paste0("SELECT MAX(", size, ") n FROM (", query, ") s"))$n
  if (is.finite(largest)) {
    if (largest > .mod_resource_config()$r_mb * 1e6) stop("One row exceeds the R buffer allowance.")
    batch_rows <- min(batch_rows, max(1, floor(.mod_resource_config()$r_mb * 1e6 / largest)))
  }
  result <- DBI::dbSendQuery(con, query)
  on.exit(DBI::dbClearResult(result), add = TRUE)
  total <- 0
  repeat {
    .mod_resource_guard()
    d <- DBI::dbFetch(result, n = batch_rows)
    if (!nrow(d)) break
    if (as.numeric(utils::object.size(d)) > .mod_resource_config()$r_mb * 1e6) stop("A fetched batch exceeds the R buffer allowance; reduce batch_rows.")
    FUN(d)
    total <- total + nrow(d)
  }
  invisible(total)
}
