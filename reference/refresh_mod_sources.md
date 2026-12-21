# Accept changed external sources or relink identical moved CH3 files

Accept changed external sources or relink identical moved CH3 files

## Usage

``` r
refresh_mod_sources(mod_db, paths = NULL, accept_changes = FALSE)
```

## Arguments

- mod_db:

  A mod_db object using external storage.

- paths:

  Optional new paths, in the order returned by get_mod_sources().

- accept_changes:

  Accept different file contents. FALSE permits only relocation of files
  with matching checksums; TRUE marks existing managed results stale. If
  checksums were skipped at creation, TRUE is required and records a new
  baseline.

## Value

Invisibly, mod_db. No summaries are automatically recomputed.
