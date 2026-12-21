# Connect to an existing ModSeqR database

Opens a persistent DuckDB connection to a `.mod.db` file that already
exists on disk and returns a `mod_db` object ready for use in the
pipeline. Only one connection per database file is allowed at a time; a
second call to `connect_mod_db()` for the same file while a connection
is live will error with a clear message.

## Usage

``` r
connect_mod_db(db_path, memory_limit = NULL, temp_dir = NULL, threads = NULL)
```

## Arguments

- db_path:

  Character. Path to the `.mod.db` file. The `.mod.db` suffix is
  appended automatically if missing.

- memory_limit:

  Character or `NULL`. DuckDB memory cap (e.g. `"16GB"`, `"32768MB"`).
  When `NULL`, an internal heuristic (~50% of detected RAM) is used.

- temp_dir:

  Character or `NULL`. Directory DuckDB uses for spill-to-disk scratch
  files. When `NULL`, the database path with a .scratch suffix is used.
  Choose a disk-backed volume.

- threads:

  Integer or `NULL`. DuckDB thread count. When `NULL`, up to four
  logical cores are used.

## Value

A `mod_db` object with an open persistent DuckDB connection.

## Details

The connection is closed automatically when the `mod_db` object is
garbage-collected. You can also close it explicitly with
[`disconnect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/disconnect_mod_db.md).

## See also

[`disconnect_mod_db`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/disconnect_mod_db.md),
[`make_mod_db`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_db.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Connect to an existing database with auto-detected resources
mod_db <- connect_mod_db("my_analysis.mod.db")

# Connect with explicit resource caps
mod_db <- connect_mod_db("my_analysis.mod.db",
  memory_limit = "32GB",
  threads      = 8
)

# Attempting a duplicate connection raises a clear error
mod_db2 <- connect_mod_db("my_analysis.mod.db")
#> Error: 'my_analysis.mod.db' already has an active connection.
#> Call disconnect_mod_db() first or let the existing object go out of scope.

# Disconnect explicitly, then reconnect
disconnect_mod_db(mod_db)
mod_db <- connect_mod_db("my_analysis.mod.db")

# Pipe a full analysis on an existing database
mod_db <- connect_mod_db("my_analysis.mod.db") |>
  summarize_mod_windows() |>
  calc_mod_diff(
    cases = c("caseA", "caseB"),
    controls = c("ctrlA", "ctrlB")
  )
} # }
```
