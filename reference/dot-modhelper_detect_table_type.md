# Detect the logical type of a mod database table from its columns

Returns one of `"regions"`, `"windows"`, `"positions"`, `"mod_diff"`,
`"reads"`, or `"calls"`.

## Usage

``` r
.modhelper_detect_table_type(con, table_name)
```

## Arguments

- con:

  A DBI connection.

- table_name:

  Character. Name of the table to inspect.

## Value

Character scalar.
