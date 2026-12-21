# Execute an Expression on a DuckDB Table with Optional Materialization

Connects to a DuckDB database, evaluates a user-supplied expression on a
specified table, and either collects the result into R or computes and
stores it as a new table in the database.

## Usage

``` r
run_mod_dplyr(
  mod_db,
  table_name,
  expr,
  mode = c("collect", "compute", "lazy"),
  output_table = NULL,
  max_rows = NULL,
  memory_mb = NULL,
  allow_large = FALSE,
  dependencies = table_name,
  resume = TRUE,
  reuse = TRUE,
  overwrite = TRUE
)
```

## Arguments

- mod_db:

  Path to the DuckDB database file (e.g., \`"my_data.mod.db"\`).

- table_name:

  Name of the table in the database to operate on.

- expr:

  A function taking one argument (\`tbl_ref\`) and returning a lazy
  \`dplyr\` expression. The table reference (\`tbl_ref\`) will be passed
  as a \`tbl()\` object connected to the database.

- mode:

  One of \`"collect"\` (default) or \`"compute"\`. If \`"collect"\`, the
  result is returned as a data frame in R. If \`"compute"\`, the result
  is stored as a new table in the database.

- output_table:

  Required if \`mode = "compute"\`. Name of the output table to create
  or overwrite with the result of \`expr(tbl_ref)\`.

- max_rows:

  Maximum rows collected. Default NULL returns every row; collection
  still stops with an error if the result exceeds the R buffer allowance
  (`memory_mb`), so a large result is never silently truncated.

- memory_mb:

  R collection buffer allowance in MB.

- allow_large:

  Explicitly bypass the collection-memory guard.

- dependencies:

  All input table names used by expr, for lineage and validation.

- resume, reuse, overwrite:

  Resume a matching query, reuse validated results, or replace after
  success.

## Value

If `mode = "collect"`, returns a data frame directly. If
`mode = "compute"`, invisibly returns the `"mod_db"` object (connection
closed). In compute mode, `last_result` is set to a tibble with columns
`sample_name` and `n` if the output table contains a `sample_name`
column, otherwise a single integer row count.

## Examples

``` r
if (FALSE) { # \dontrun{
# Collect results of a filtered table into R
run_mod_dplyr(
  mod_db = "my_data.mod.db",
  table_name = "methylation_data",
  expr = function(tbl_ref) dplyr::filter(tbl_ref, score > 0.5),
  mode = "collect"
)

# Store the filtered result in a new table inside the database
run_mod_dplyr(
  mod_db = "my_data.mod.db",
  table_name = "methylation_data",
  expr = function(tbl_ref) dplyr::filter(tbl_ref, score > 0.5),
  mode = "compute",
  output_table = "filtered_data"
)
} # }
```
