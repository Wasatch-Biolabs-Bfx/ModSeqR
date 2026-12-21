# Get Database Statistics

Prints a summary of the mod database, including file size, table names,
and unique sample names.

## Usage

``` r
get_mod_dbinfo(mod_db)
```

## Arguments

- mod_db:

  A `"mod_db"` object or a character path to a `.mod.db` file.

## Value

Invisibly returns a named list with elements `tables` (character vector
of table names), `sample_names` (character vector), and `num_samples`
(integer).

## Examples

``` r
if (FALSE) { # \dontrun{
get_mod_dbinfo("my_data.mod.db")

# Capture stats programmatically
info <- get_mod_dbinfo("my_data.mod.db")   # list(tables, sample_names, num_samples)
} # }
```
