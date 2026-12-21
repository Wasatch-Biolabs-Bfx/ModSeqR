# Disconnect from a ModSeqR database

Closes the DuckDB connection held by a `mod_db` object and removes it
from the duplicate-connection registry. After disconnecting, pipeline
functions will re-open the connection lazily on the next call, or you
can call
[`connect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md)
to reconnect explicitly.

## Usage

``` r
disconnect_mod_db(mod_db)
```

## Arguments

- mod_db:

  A `mod_db` object with an active (or already closed) connection.

## Value

`mod_db` invisibly (connection slot is now closed).

## See also

[`connect_mod_db`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md)

## Examples

``` r
if (FALSE) { # \dontrun{
mod_db <- connect_mod_db("my_analysis.mod.db")
# ... run pipeline steps ...
disconnect_mod_db(mod_db)
# Reconnect when needed
mod_db <- connect_mod_db("my_analysis.mod.db")
} # }
```
