# Inspect and prune owned recovery and previous-result storage

Inspect and prune owned recovery and previous-result storage

## Usage

``` r
prune_mod_storage(
  mod_db,
  execute = FALSE,
  previous = FALSE,
  layouts = FALSE,
  caches = FALSE
)
```

## Arguments

- mod_db:

  A mod_db object.

- execute:

  FALSE returns a deletion plan; TRUE removes those owned artifacts.

- previous:

  Include superseded tables and conversion backups.

- layouts:

  Include reusable read layouts when no run is running or failed.

- caches:

  Include unused managed position/QC caches and cache-union views.

## Value

Data frame of candidate artifact types and names.

## Details

Never removes source CH3 files or current output tables. Dropping tables
does not promise immediate DuckDB file shrinkage. Failed jobs are
retained.
