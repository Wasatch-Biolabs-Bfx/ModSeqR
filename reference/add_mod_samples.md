# Add immutable CH3 files to an external project

Add immutable CH3 files to an external project

## Usage

``` r
add_mod_samples(mod_db, ch3_files, append_to_samples = FALSE)
```

## Arguments

- mod_db:

  A mod_db object using external storage.

- ch3_files:

  Named vector of individual CH3 paths; names are sample names.

- append_to_samples:

  Allow additional files for existing sample names.

## Value

Invisibly, mod_db. Dependent analyses are marked stale.
