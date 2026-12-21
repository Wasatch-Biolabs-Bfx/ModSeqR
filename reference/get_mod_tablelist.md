# Get Table Names from a mod Database

Returns a character vector of all table names in a `.mod.db` database
and prints them to the console.

## Usage

``` r
get_mod_tablelist(mod_db)
```

## Arguments

- mod_db:

  A `"mod_db"` object or a character path to a `.mod.db` file.

## Value

Invisibly returns a character vector of table names.

## Examples

``` r
if (FALSE) { # \dontrun{
tables <- get_mod_tablelist("my_data.mod.db")

# Or from an existing mod_db object
tables <- get_mod_tablelist(mod_db)
} # }
```
