# Check that required columns are present in a database table

Stops with an informative error if any required columns are missing.

## Usage

``` r
.modhelper_check_cols(con, table_name, required_cols)
```

## Arguments

- con:

  A DBI connection.

- table_name:

  Character. Name of the table to check.

- required_cols:

  Character vector of required column names.

## Value

Invisibly returns `TRUE` if all columns are present.
