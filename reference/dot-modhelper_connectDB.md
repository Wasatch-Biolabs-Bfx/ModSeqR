# Connect to a Database (internal)

Ensures that `mod_db` has an open DuckDB connection. If the connection
is already live it is reused; otherwise one is opened lazily. Bare
character strings are no longer accepted — callers must pass a `mod_db`
object created by
[`make_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_db.md)
or
[`connect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md).

## Usage

``` r
.modhelper_connectDB(mod_db)
```

## Arguments

- mod_db:

  An object of class `mod_db`.

## Value

The same `mod_db` object with a live connection in `.conn_env$con`.
