# Convert stored calls to durable external Parquet

Convert stored calls to durable external Parquet

## Usage

``` r
convert_mod_storage(mod_db, directory = NULL, row_group_size = 131072)
```

## Arguments

- mod_db:

  A mod_db object.

- directory:

  New directory for projected call files, beside the database by
  default.

- row_group_size:

  Parquet row-group target, at least 2048 rows.

## Value

Invisibly, mod_db.

## Details

Writes one chromosome-sorted file per sample and verifies all rows
before replacing calls with an external view. The old table is retained
in the catalog. Conversion needs temporary disk space for both
representations.
