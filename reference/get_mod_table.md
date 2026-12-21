# Collect Table from DuckDB Database as Tibble

This function connects to a DuckDB database and collects a specified
table as a tibble.

## Usage

``` r
get_mod_table(
  mod_db,
  table_name,
  max_rows = NULL,
  columns = NULL,
  filter = NULL,
  mode = c("collect", "lazy"),
  memory_mb = NULL,
  allow_large = FALSE
)
```

## Arguments

- mod_db:

  A list containing the database file path. This should be a valid
  "mod_db" class object.

- table_name:

  A string representing the name of the table to collect from the
  database.

- max_rows:

  Maximum returned rows. Default NULL returns every row; collection
  still stops with an error if the result exceeds the R buffer allowance
  (`memory_mb`), so a large table is never silently truncated.

- columns:

  Optional column projection.

- filter:

  Optional function transforming the lazy source before projection.

- mode:

  collect (default) or lazy.

- memory_mb:

  R buffer allowance in MB; defaults to the shared resource
  configuration.

- allow_large:

  Explicitly bypass the estimated collection-memory guard.

## Value

A tibble in collect mode or a lazy database table in lazy mode. Missing
tables and oversized collections raise an error.

## Details

Collection estimates scalar/string buffer size in SQL before transfer. A
row cap returns the first available rows and prints a message when
truncated; it is not a random sample. Lazy mode does not collect. Use
iterate_mod_table() for full scans.

## Examples

``` r
if (FALSE) { # \dontrun{
mod_db <- "my_data.mod.db"
positions <- get_mod_table(mod_db, "positions")
} # }
```
