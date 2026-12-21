# Preview the First Rows of a Database Table

Prints and returns the first `n` rows of a table in the `.mod.db`
database. Defaults to `mod_db$current_table` when `table_name` is
omitted.

## Usage

``` r
peek_mod_table(mod_db, table_name = NULL, n = 6)
```

## Arguments

- mod_db:

  A `"mod_db"` object or a character path to a `.mod.db` file.

- table_name:

  Character. Name of the table to preview. Defaults to
  `mod_db$current_table`.

- n:

  Integer. Number of rows to return. Default: `6`.

## Value

Invisibly returns a tibble of the first `n` rows.

## Examples

``` r
if (FALSE) { # \dontrun{
# Print and capture a preview
preview <- peek_mod_table(mod_db, "mod_windows", n = 10)

# Use current_table default
preview <- peek_mod_table(mod_db)
} # }
```
