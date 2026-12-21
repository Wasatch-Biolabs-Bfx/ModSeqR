# Iterate through a projected table without retaining all rows

Iterate through a projected table without retaining all rows

## Usage

``` r
iterate_mod_table(
  mod_db,
  table_name,
  FUN,
  batch_rows = 10000,
  columns = NULL,
  filter = NULL
)
```

## Arguments

- mod_db:

  A mod_db object.

- table_name:

  Input relation.

- FUN:

  Function called with each data frame. Its return value is discarded.

- batch_rows:

  Maximum rows per callback.

- columns:

  Optional column names.

- filter:

  Optional function transforming a lazy input table.

## Value

Number of processed rows invisibly.

## Details

The callback must not execute SQL on the same connection while its
cursor is open. It owns any objects it retains. A batch is also checked
against the configured R buffer allowance after fetching.
