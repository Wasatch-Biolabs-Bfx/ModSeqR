# Open a portable ModSeqR project

Open a portable ModSeqR project

## Usage

``` r
open_mod_project(directory, ...)
```

## Arguments

- directory:

  A directory created by pack_mod_project().

- ...:

  Resource settings forwarded to connect_mod_db().

## Value

A connected mod_db object with relocated source and recovery paths.
