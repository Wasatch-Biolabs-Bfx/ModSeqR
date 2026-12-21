# Inspect or verify external CH3 sources

Inspect or verify external CH3 sources

## Usage

``` r
get_mod_sources(mod_db, verify_checksum = FALSE)
```

## Arguments

- mod_db:

  A mod_db object.

- verify_checksum:

  Re-read file contents to verify stored checksums. Requires a baseline
  recorded by make_mod_db(checksum=TRUE).

## Value

Source paths, samples, sizes, modification times and checksums.
