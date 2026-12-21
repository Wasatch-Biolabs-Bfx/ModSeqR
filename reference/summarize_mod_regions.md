# Summarize methylation by annotated regions

Aggregates call-level rows from `input_table` (typically `"calls"`) into
per-sample region summaries written to `output_table` (default
`"regions"`). Regions are provided via a BED/TSV/CSV file with columns
`chrom`, `start`, `end`, and optional `region_name`. For each region the
function computes: number of unique positions where modification could
occur (rows), total calls, per-class counts, and per-class fractions.

## Usage

``` r
summarize_mod_regions(
  mod_db,
  input_table = "calls",
  output_table = "regions",
  region_file,
  join = c("inner", "left", "right"),
  chrs = NULL,
  samples = NULL,
  mod_code = c("m", "h", "m + h"),
  unmod_code = "-",
  unmod_label = "c",
  min_num_calls = 1,
  batch_size = NULL,
  overwrite = TRUE,
  use_cache = TRUE,
  reuse = TRUE,
  resume = TRUE
)
```

## Arguments

- mod_db:

  Path to a `.mod.db` DuckDB file or a `"mod_db"` object. A connection
  is opened via internal helpers and cleaned on return.

- input_table:

  Source table containing call-level records (default `"calls"`). Also
  accepts position counts with sample_name, chrom, start, num_calls and
  the selected modification count columns. Overlapping windows are not
  position inputs.

- output_table:

  Destination table name (default `"regions"`).

- region_file:

  Database annotation table name or BED/TSV/CSV/Parquet path with
  columns `chrom`, `start`, `end` and optional `region_name`. If
  missing, `region_name` is synthesized as `"chrom_start_end"`.

- join:

  Join type between positions and regions: one of `"inner"`, `"left"`,
  or `"right"` (default `"inner"`).

- chrs:

  Optional character vector of chromosome filters. If `NULL` (default),
  all chromosomes present in the data are used.

- samples:

  Optional character vector of `sample_name`s to include. If `NULL`, all
  samples present in `input_table` are processed.

- mod_code:

  Character vector of modification specs to count (single codes or
  `"code1 + code2"` combinations). Default `c("m","h","m + h")`.

- unmod_code:

  Call code representing unmodified (default `"-"`).

- unmod_label:

  Label used to name unmodified columns (default `"c"`).

- min_num_calls:

  Minimum total calls required at the *region* level to be written
  (default `1`). Regions below this threshold are skipped.

- batch_size:

  Genomic span of annotation-start blocks; NULL uses
  configure_mod_resources(). Long annotations may span additional bases.

- overwrite:

  Permit atomic replacement of an existing output after success.
  Previous data are retained under a versioned name. FALSE rejects
  replacement.

- use_cache:

  Reuse validated per-position counts for raw inputs, default TRUE.

- reuse:

  Reuse a matching completed region summary after validation.

- resume:

  Resume committed sample/chromosome partitions after interruption.

## Value

(Invisibly) a `"mod_db"` object pointing to the same DB file with
`current_table` set to `output_table`. The created table has columns:

- `sample_name`, `region_name`, `chrom`, `start`, `end`, `num_sites`,
  `num_calls`,

- for each label in `c(unmod_label, parsed(mod_code))`:
  `<label>_counts`, `<label>_frac`.

`last_result` is set to a tibble with columns `sample_name` and `n` (row
count per sample in the output table).

## Details

Annotations are read in SQL and normalized to half-open intervals. Exact
duplicate regions are removed. Basic chromosome-prefix harmonization is
preserved. Each sample and annotation-start block commits independently.
Position caches are reused across windows and annotations, including
unchanged samples after cohort additions. Counts are recomputed from
inside-region positions, never summed from overlapping windows.

## How modification codes work

Pass `mod_code` as single codes (e.g. `"m"`, `"h"`, `"a"`) or
combinations with `"+"` (e.g. `"m + h"`). Labels are created by removing
spaces and `"+"` (e.g. `"m + h"` → `"mh"`). For each label the table
includes `<label>_counts` and `<label>_frac`. The unmodified class is
defined by `unmod_code` (default `"-"`), named using `unmod_label`
(default `"c"` → `c_counts`, `c_frac`).

## Recovery and reuse

Matching completed summaries are reused after input/output validation.
Each sample/chromosome partition commits its rows and completion marker
together. Repeat the same call after interruption to resume. Changed
input or parameters require a new output name or resume=FALSE. See
[`get_mod_run_status`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_run_status.md).

## Coordinates

An anchored position contributes when annotation start \<= position
start and position start \< annotation end (0-based half-open
intervals). Position zero is included.

## See also

[`make_mod_db`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_db.md),
[`summarize_mod_positions`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_positions.md),
[`summarize_mod_windows`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_windows.md),
[`calc_mod_diff`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Default m/h summary by regions
summarize_mod_regions(
  mod_db      = "my_db.mod.db",
  region_file = "islands_hg38.bed"
)

# Novel 'a' code and m+h combination, annotation-preserving right join
summarize_mod_regions(
  mod_db = "my_db.mod.db",
  region_file = "islands_hg38.csv",
  mod_code = c("a", "m + h"),
  join = "right",
  min_num_calls = 10
)
} # }
```
