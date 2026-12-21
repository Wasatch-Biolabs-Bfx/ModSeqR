# Inspect window recovery and output versions

Inspect window recovery and output versions

## Usage

``` r
get_mod_window_status(mod_db, output_table = NULL)
```

## Arguments

- mod_db:

  A mod_db object.

- output_table:

  Optional output name to inspect; NULL returns all runs.

## Value

A data frame of run IDs, status, result and previous table names,
staging schema, coordinate convention, creation time and last error.
