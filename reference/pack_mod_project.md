# Package a database and its durable dependencies

Package a database and its durable dependencies

## Usage

``` r
pack_mod_project(mod_db, directory)
```

## Arguments

- mod_db:

  A mod_db object.

- directory:

  New destination project directory; must not exist.

## Value

The project directory invisibly.

## Details

Includes CH3 sources, recovery files and reusable read layouts. Scratch
spills are excluded. Run with no concurrent analyses. The package is a
portable directory, not a compressed archive; open it with
open_mod_project().
