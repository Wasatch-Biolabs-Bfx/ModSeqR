# Export a table to CSV or Parquet with durable partition recovery

Exports a single table from a mod database to a CSV file using DuckDB's
native `COPY` command (efficient; does not pull data into R).

## Usage

``` r
export_mod_table(
  mod_db,
  table_name = "positions",
  out_path,
  table = NULL,
  format = c("csv", "parquet"),
  partition_by = NULL,
  columns = NULL,
  row_group_size = 131072,
  resume = TRUE,
  overwrite = FALSE
)
```

## Arguments

- mod_db:

  A string. The path to the `.mod.db` DuckDB database.

- table_name:

  A string specifying the table to export from the database. Default is
  `"positions"`.

- out_path:

  A string. Either a directory path (the file is named
  `<table_name>.csv` automatically) or a full `.csv` file path.

- table:

  Deprecated. Use `table_name` instead.

- format:

  CSV (default) or Parquet.

- partition_by:

  Optional column names; produces a directory with one file per
  combination.

- columns:

  Optional projected columns to export.

- row_group_size:

  Parquet row-group target, at least 2048.

- resume:

  Resume completed partition files after checksum verification.

- overwrite:

  Replace an existing destination after retaining a sibling previous
  version; default FALSE.

## Value

Invisibly returns the `"mod_db"` object (connection closed on return).
`last_result` is set to the output file path (character).

## Details

Exports run in DuckDB. Completed partition files have checksums and
survive interruption. A sibling staging directory is published after all
parts finish; existing destinations are retained under a sibling
previous-version name when overwrite=TRUE. Single-file output has one
checkpoint; partition_by enables finer recovery. Keep the database and
sibling staging files together to resume.
