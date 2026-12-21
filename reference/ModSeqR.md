# ModSeqR: Methylation Data Analysis from Nanopore Sequencing

ModSeqR is an R package developed by Wasatch Biolabs for efficient
preprocessing, summarization, and visualization of methylation data. It
supports native DNA methylation sequencing workflows and is optimized
for high-throughput pipelines.

## Features

\- Database-backed storage using DuckDB - Sliding window, positional,
regional, and read-level summarization of methylation levels - Support
for multiple methylation contexts - Quality Control Visualization -
Efficient Differential Methylation Analysis

## The mod_db object

Most ModSeqR functions accept and return an object of class `"mod_db"`,
a named list with five slots:

- `db_file`:

  Character. Path to the `.mod.db` DuckDB file on disk.

- `current_table`:

  Character or `NULL`. Name of the most recently written or active
  table; updated automatically by pipeline functions.

- `last_result`:

  The most recently computed in-memory result (e.g., a correlation
  matrix, a PCA list). `NULL` if no result has been stored yet. Retrieve
  with `get_mod_result(mod_db)` or `mod_db$last_result`.

- `config`:

  Named list of DuckDB resource settings supplied at connection time:
  `memory_limit`, `temp_dir`, `threads`. `NULL` values fall back to
  auto-detected defaults (~50% of RAM, a scratch directory beside the
  database, up to four logical cores).

- `.conn_env`:

  Environment (reference semantics) that holds the live DBI connection
  (`con`) and the normalised file path (`db_key`) used by the
  duplicate-connection registry. Do not access this slot directly — use
  [`connect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md),
  [`disconnect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/disconnect_mod_db.md),
  or let the connection open lazily when the first pipeline function
  runs.

Printing a `mod_db` object (e.g., `print(mod_db)` or just typing the
variable name) shows the key slots:


    <mod_db object>
    Database file:
      my_data.mod.db
    Current table:
      mod_diff_windows
    Connection:
      persistent (open)
    Last result: <matrix> [6 x 6]

Because most functions return `invisible(mod_db)`, they can be chained
with the native pipe:


    mod_db <- make_mod_db(ch3_files, "my_db") |>
      summarize_mod_windows()              |>
      calc_mod_diff(cases = ..., controls = ...)

**Connection lifecycle**

[`make_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_db.md)
closes its build connection and returns a *disconnected* object. The
first pipeline call auto-opens a connection lazily. To connect to a
database that already exists on disk, use
[`connect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md).
To close explicitly, use
[`disconnect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/disconnect_mod_db.md).
The connection closes automatically when the `mod_db` object is
garbage-collected.


    # New database — auto-connects on first pipeline call
    mod_db <- make_mod_db(ch3_files, "my_db") |>
      summarize_mod_windows()              |>
      calc_mod_diff(cases = ..., controls = ...)

    # Existing database — connect explicitly
    mod_db <- connect_mod_db("my_db.mod.db")
    mod_db <- summarize_mod_windows(mod_db)
    disconnect_mod_db(mod_db)   # or let GC handle it

Functions that compute an in-memory result (`calc_mod_samplecor`,
`plot_mod_pca`, `calc_mod_diff`) store it in `last_result` so it can be
retrieved after the pipe without breaking the chain:


    mod_db    <- calc_mod_samplecor(mod_db)
    cor_mat   <- get_mod_result(mod_db)   # numeric correlation matrix

    mod_db    <- plot_mod_pca(mod_db)
    pca_list  <- get_mod_result(mod_db)   # list(pca = <prcomp>, scores = <data frame>)

## References

Wasatch Biolabs (2025). \*ModSeqR: Tools for Methylation Analysis in
Clinical and Research Settings.\* https://www.wasatchbiolabs.com/

For bug reports and feature requests:
https://github.com/Wasatch-Biolabs-Bfx/ModSeqR

## See also

Useful links:

- <https://github.com/Wasatch-Biolabs-Bfx/ModSeqR>

- <https://wasatch-biolabs-bfx.github.io/ModSeqR/>

## Author

Jonathon Hill <jonathon@wasatchbiolabs.com> (aut, cre) Hailey Zimmerman
<hailey@renewbt.com> (aut)
