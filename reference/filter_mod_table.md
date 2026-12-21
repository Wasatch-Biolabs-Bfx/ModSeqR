# Filter a DuckDB Table and Save to a New Table

Applies filter conditions to a table in a DuckDB database and saves the
result to a new or replaced output table. This is done lazily using
\`dbplyr\`, so the filtering is translated to SQL and executed inside
the database (not in R).

## Usage

``` r
filter_mod_table(
  mod_db,
  input_table,
  output_table,
  ...,
  resume = TRUE,
  reuse = TRUE,
  overwrite = TRUE
)
```

## Arguments

- mod_db:

  Path to the DuckDB database file (e.g., \`"my_data.mod.db"\`).

- input_table:

  Name of the table to filter.

- output_table:

  Name of the output table to create or overwrite with the filtered
  results.

- ...:

  Filtering expressions (e.g., \`score \> 0.5\`, \`gene_id == "abc"\`).
  These are unquoted expressions passed directly to \`dplyr::filter()\`.

- resume, reuse, overwrite:

  Resume blocks, reuse validated outputs, or atomically replace an
  existing result.

## Value

Invisibly returns the updated `"mod_db"` object. `last_result` is set to
a tibble with columns `sample_name` and `n` (row count per sample) if
the output table contains a `sample_name` column, otherwise a single
integer row count.

## Examples

``` r
if (FALSE) { # \dontrun{
filter_mod_table(
  mod_db = train_db,
  input_table = "collapsed_windows",
  output_table = "collapsed_windows",
  !(chrom %in% c("chrX", "chrY"))
)
} # }
```
