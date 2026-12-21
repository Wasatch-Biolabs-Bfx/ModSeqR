# Create a Modifications DuckDB from Parquet CH3 files (with optional sample naming)

Build a DuckDB database containing filtered modification call data from
one or more `.ch3` parquet files. Inputs may be individual files,
directories (expanded to all `*.ch3` files), or a \*\*named character
vector\*\* where names are used as `sample_name`s in the output.

## Usage

``` r
make_mod_db(
  ch3_files,
  db_name,
  chrom = NULL,
  min_read_length = 50,
  min_call_prob = 0.9,
  min_base_qual = 10,
  flag = NULL,
  threads = NULL,
  memory_limit = NULL,
  temp_dir = NULL,
  batch_size = NULL,
  storage = c("external", "materialized"),
  checksum = TRUE
)
```

## Arguments

- ch3_files:

  Character vector of CH3 parquet file paths and/or directories. May be
  a *named* vector to assign `sample_name`s explicitly; any entry of the
  form `NAME=PATH` is also accepted. Directories are scanned
  (non-recursively) for `*.ch3` files. Must not be empty.

- db_name:

  Path (without or with `.mod.db` extension) for the DuckDB database to
  be created; `.mod.db` is appended if missing.

- chrom:

  Optional chromosome filter. Either a single string (e.g., `"chr1"`) or
  a character vector (e.g., `c("chr1","chr2","chrX")`). If `NULL`, all
  chromosomes are included.

- min_read_length:

  Minimum read length to keep (default `50`).

- min_call_prob:

  Minimum call probability to keep (default `0.9`).

- min_base_qual:

  Minimum base quality to keep (default `10`).

- flag:

  Optional numeric flag value to require; if `NULL`, no flag filter.

- threads:

  Integer DuckDB thread count. If `NULL`, an internal heuristic (up to
  four cores) is used.

- memory_limit:

  DuckDB memory limit string (e.g. `"16384MB"`). If `NULL`, an internal
  heuristic (~50% of detected RAM) is used.

- temp_dir:

  Directory DuckDB uses for spill-to-disk scratch files. If `NULL`, a
  directory beside the database is used.

- batch_size:

  Optional integer number of `.ch3` files to process per batch. If
  `NULL`, batches contain at most 32 files. This bounds schema checks,
  external sample-count scans, and materialized imports. A large
  individual file streams through DuckDB; `batch_size` limits files, not
  rows.

- storage:

  External (default) creates a calls view over immutable CH3 files;
  materialized copies filtered calls into DuckDB. External files must
  remain available. Ordinary access checks size/mtime.

- checksum:

  Logical; record source checksums for external storage (default
  `TRUE`). Set `FALSE` to skip the extra full-file read. Size and mtime
  checks remain active, but checksum verification and verified
  relocation require a stored checksum baseline. Ignored for
  materialized storage.

## Value

(Invisibly) a disconnected `mod_db` object with five slots: `db_file`,
`current_table` (`"calls"`), `last_result` (tibble of row counts per
sample), `config`, and `.conn_env` (connection environment, initially
closed). Pass the result to any pipeline function — the connection opens
automatically on first use — or call
[`connect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md)
to open it explicitly.

## Details

The function opens a private DuckDB connection for the build, registers
a `calls` view (or materialized table), closes that connection and
returns a *disconnected* `mod_db` object. The connection is opened
lazily the first time a pipeline function is called, or explicitly via
[`connect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md).

**What it does**

- Expands `ch3_files` (handling directories and named entries) into a
  mapping of source files and optional `sample_name`s.

- Configures DuckDB resource limits (memory, threads, temp directory) at
  connection time so spill-to-disk is active from the first query.

- Rejects nonempty existing databases to preserve analyses.

- Registers a persistent external view, or copies filtered calls with
  materialized storage. The `calls` relation contains columns:
  `sample_name`, `chrom`, `start`, `end`, `read_position`, `call_code`,
  `read_length`, `call_prob`, `base_qual`, `flag`. When names are not
  given for inputs, `sample_name` defaults to the file stem.
  Materialized imports can be split using `batch_size`. External
  creation optionally reads each file for its checksum, then scans
  filtered calls for sample counts. Schemas are checked in bounded
  batches. Compatible standard CH3 columns use a declared reader schema;
  legacy files retain schema compatibility. External sample counts are
  combined from bounded file batches. The private build connection
  disables external-file and Parquet-metadata caching where supported,
  so read buffers are not retained between batches. Materialized batches
  are checkpointed to disk. DuckDB can spill supported operations into
  `temp_dir`, within the configured scratch quota.

- Applies pushdown filters based on `chrom`, `min_read_length`,
  `min_call_prob`, `min_base_qual`, and `flag`.

**Side effects and performance**

- Creates a DuckDB file at `db_name`; rejects nonempty existing
  databases.

- Uses a temp directory for DuckDB spills (controlled by `temp_dir`).

- A temporary in-memory table `file_map` may be created for input
  mapping.

## Input forms

- **Files**: `c("a.ch3", "b.ch3")`

- **Directories**: `c("dir_of_ch3s/")` (expands to all `*.ch3`)

- **Named files/dirs**: `c(SampleA = "a.ch3", SampleB = "dir/")` — names
  become `sample_name`. If a name is not provided, the filename stem
  (without `.ch3`) is used.

## See also

[`connect_mod_db`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md),
[`summarize_mod_positions`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_positions.md),
[`summarize_mod_regions`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_regions.md),
[`summarize_mod_windows`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_windows.md),
[`get_mod_dbinfo`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_dbinfo.md),
[`get_mod_tableinfo`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_tableinfo.md),
[`calc_mod_diff`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# 1) Directory of CH3 files (non-recursive scan for *.ch3)
mod_db <- make_mod_db(
  ch3_files = "path/to/ch3_dir",
  db_name = "my_db"
)

# 2) Explicit files (auto-sample names from stems)
mod_db <- make_mod_db(
  ch3_files = c("A.ch3", "B.ch3"),
  db_name = "two_samples.mod.db",
  min_read_length = 100, min_base_qual = 10
)

# 3) Named inputs (sample_name set from names)
mod_db <- make_mod_db(
  ch3_files = c(
    Sample1 = "../CH3/Sample1.ch3",
    Sample2 = "../CH3/Sample2.ch3"
  ),
  db_name = "My_DB",
  min_base_qual = 10,
  min_read_length = 100
)

# 4) Filter to specific chromosomes, explicit resource caps
mod_db <- make_mod_db(
  ch3_files    = c(S1 = "A.ch3", S2 = "B.ch3"),
  db_name      = "chr1_chrX_only",
  chrom        = c("chr1", "chrX"),
  memory_limit = "32GB",
  threads      = 8
)

# 5) Connect to the same database later in a new session
mod_db <- connect_mod_db("My_DB.mod.db")
} # }
```
