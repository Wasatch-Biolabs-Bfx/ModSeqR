# Get Column Names from a DuckDB Table

Returns a character vector of column names from a specified table in a
`.mod.db` database.

## Usage

``` r
get_mod_cols(mod_db, table_name)
```

## Arguments

- mod_db:

  A `"mod_db"` object or a character path to a `.mod.db` file.

- table_name:

  Character. Name of the table whose column names are to be retrieved.

## Value

Invisibly returns a character vector of column names. Also prints the
names to the console.

## Examples

``` r
if (FALSE) { # \dontrun{
cols <- get_mod_cols("my_data.mod.db", "mod_windows")
} # }
```
