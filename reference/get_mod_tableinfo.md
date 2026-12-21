# Get Table Information from mod Database

Prints a summary of a specified table in a `.mod.db` database, including
total record count, per-sample record counts (when a `sample_name`
column exists), and column names.

## Usage

``` r
get_mod_tableinfo(mod_db, table_name)
```

## Arguments

- mod_db:

  A `"mod_db"` object or a character path to a `.mod.db` file.

- table_name:

  Character. Name of the table to summarize.

## Value

Invisibly returns a named list with elements `table` (table name),
`num_records` (integer), `sample_counts` (data frame or `NULL`), and
`columns` (character vector of column names).

## Examples

``` r
if (FALSE) { # \dontrun{
get_mod_tableinfo("my_data.mod.db", table_name = "mod_windows")

# Capture programmatically
info <- get_mod_tableinfo(mod_db, "mod_windows")
info$num_records
info$columns
} # }
```
