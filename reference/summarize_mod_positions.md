# Summarize per-position methylation calls into a DuckDB table

Aggregates row-level mod calls (from `input_table`, typically `"calls"`)
into a per-sample, per-genomic-position table (`output_table`, default
`"positions"`). Counts and fractions are created for the unmodified
class and for any set of user-defined modification codes and/or
combinations (e.g., `"m"`, `"h"`, `"m + h"`, `"a"`).

## Usage

``` r
summarize_mod_positions(
  mod_db,
  input_table = "calls",
  output_table = "positions",
  chrs = NULL,
  samples = NULL,
  mod_code = c("m", "h", "m + h"),
  unmod_code = "-",
  unmod_label = "c",
  min_num_calls = 1,
  batch_size = NULL,
  overwrite = TRUE,
  reuse = TRUE,
  resume = TRUE
)
```

## Arguments

- mod_db:

  A path to a `.mod.db` DuckDB file or a `"mod_db"` object; a connection
  is opened via internal helpers and closed on return.

- input_table:

  Name of the source table containing call-level records (default
  `"calls"`). Must include at least: `sample_name`, `chrom`, `start`,
  `call_code`.

- output_table:

  Name of the destination positions table to create (default
  `"positions"`).

- chrs:

  Optional character vector of chromosome filters. If `NULL` (default),
  all chromosomes present in the data are used.

- samples:

  Optional character vector of `sample_name`s to include. If `NULL`, all
  samples present in `input_table` are processed.

- mod_code:

  Character vector of modification specifications to count. Each entry
  is either a single code (e.g., `"m"`, `"h"`, `"a"`) or a
  `"code1 + code2"` combination. Default: `c("m","h","m + h")`.

- unmod_code:

  The call code representing unmodified calls (default `"-"`).

- unmod_label:

  Label used to name unmodified columns (default `"c"` yielding
  `c_counts` and `c_frac`).

- min_num_calls:

  Minimum total calls required at a position to be written (default
  `1`).

- batch_size:

  Genomic bases per preparation/checkpoint block; NULL uses
  configure_mod_resources().

- overwrite:

  Permit atomic replacement of an existing output after success.
  Previous data are retained under a versioned name. FALSE rejects
  replacement.

- reuse:

  Reuse a completed matching summary after validating its input and
  output.

- resume:

  Resume committed sample/chromosome partitions after interruption.

## Value

(Invisibly) a `"mod_db"` object pointing to the same DB file with
`current_table` set to `output_table`. The created table has columns:

- `sample_name`, `chrom`, `start`, `end`, `num_calls`,

- for each label in `c(unmod_label, parsed(mod_code))`:
  `<label>_counts`, `<label>_frac`.

`last_result` is set to a tibble with columns `sample_name` and `n` (row
count per sample in the output table).

## Details

The function:

1.  Determines the list of samples to process (all by default, or the
    intersection with `samples`).

2.  For each sample, iterates chromosome by chromosome and inserts
    directly into a persistent recovery table using a CTE that
    aggregates per position (`num_calls`, `<label>_counts`,
    `<label>_frac`). Rows and completion markers commit together to the
    local database/WAL; DuckDB checkpoints automatically by WAL size.
    Unfinished blocks restart.

3.  Pre-creates the `output_table` schema with the appropriate dynamic
    columns. `end` is set to `start + 1`.

Positions with `num_calls < min_num_calls` are skipped. Chromosome
filtering is done in SQL.

## How modification codes work

Pass `mod_code` as character values (single codes) or `"code1 + code2"`
to build combinations. Column labels are derived by removing spaces and
`"+"`. For example:

- `mod_code = c("m", "h", "m + h")` produces columns `m_counts`,
  `h_counts`, `mh_counts`

- `mod_code = "a"` produces `a_counts`

The unmodified class is controlled by `unmod_code` (e.g., `"-"`), with a
column name prefix set by `unmod_label` (default `"c"` for `c_counts`,
`c_frac`).

## Recovery and reuse

Matching completed summaries are reused after input/output validation.
Each sample/chromosome partition commits its rows and completion marker
together. Repeat the same call after interruption to resume. Changed
input or parameters require a new output name or resume=FALSE. See
[`get_mod_run_status`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_run_status.md).

## Coordinates

Positions are anchored bases with 0-based half-open intervals \[start,
start+1). Position zero is included. Rebuild legacy position tables from
calls to recover previously omitted observations.

## See also

[`make_mod_db`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_db.md),
[`summarize_mod_regions`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_regions.md),
[`summarize_mod_windows`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_windows.md),
[`calc_mod_diff`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# From a calls table, build per-position summaries for default m/h classes:
summarize_mod_positions(
  mod_db       = "my_db.mod.db",
  input_table  = "calls",
  output_table = "positions"
)

# Restrict to specific samples and chromosomes, require at least 5 calls:
summarize_mod_positions(
  mod_db = "my_db.mod.db",
  samples = c("Cortical_Neurons", "Astrocytes"),
  chrs = c("chr1", "chrX"),
  min_num_calls = 5
)

# Count a novel code "a" and an m+h combination; rename unmodified to 'u':
summarize_mod_positions(
  mod_db       = "my_db.mod.db",
  mod_code     = c("a", "m + h"),
  unmod_code   = "-",
  unmod_label  = "u"
)

# Recompute positions while retaining the previous version:
summarize_mod_positions(
  mod_db = "my_db.mod.db",
  overwrite = TRUE, reuse = FALSE
)
} # }
```
