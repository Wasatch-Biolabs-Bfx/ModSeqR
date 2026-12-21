# Summarize modification calls in bounded, restartable windows

Computes window counts using cumulative position counts and endpoint
lookups. No position-by-offset cross product or locus data frame is
created in R.

## Usage

``` r
summarize_mod_windows(
  mod_db,
  input_table = "calls",
  output_table = "windows",
  window_size = 1000,
  step_size = 10,
  chrs = NULL,
  samples = NULL,
  mod_code = c("m", "h", "m + h"),
  unmod_code = "-",
  unmod_label = "c",
  min_num_calls = 1,
  batch_size = NULL,
  overwrite = TRUE,
  resume = TRUE,
  progress = TRUE,
  use_cache = TRUE,
  reuse = TRUE
)
```

## Arguments

- mod_db:

  A mod_db object from make_mod_db() or connect_mod_db().

- input_table:

  Raw calls, or a position-count table with num_calls and the requested
  count columns. Position inputs are anchored at start.

- output_table:

  Name of the completed window table.

- window_size:

  Positive integer window width, default 1000 bases.

- step_size:

  Positive integer distance between window starts, default 10.

- chrs:

  Optional chromosome names; NULL selects all chromosomes.

- samples:

  Optional sample names; NULL selects all samples.

- mod_code:

  Modification codes or combinations, e.g. c("m", "h", "m + h").

- unmod_code:

  Unmodified call code, default "-".

- unmod_label:

  Output label for unmodified counts, default "c".

- min_num_calls:

  Minimum calls per emitted window, at least one.

- batch_size:

  Maximum windows per SQL batch. NULL plans each partition from engine
  memory, count-column width and peak local input density. Also capped
  by the configured genomic span divided by step_size. This controls
  window output size, not the raw input or the DuckDB memory cap.

- overwrite:

  Allow replacement of an existing output. Its previous contents are
  retained under a version name recorded by get_mod_window_status().

- resume:

  Resume an unfinished matching run, default TRUE. Parameters and an
  input content fingerprint must match. FALSE starts a new run and
  retains the old run's intermediate data for inspection.

- progress:

  Display progress; interactive sessions show a progress bar,
  non-interactive sessions report partitions and periodic batch
  progress.

- use_cache:

  Reuse a validated position-count cache for raw input, default TRUE.

- reuse:

  Reuse a matching completed window summary after validating input and
  output contents. Default TRUE; reuse=FALSE forces recomputation.

## Value

Invisibly, mod_db with current_table and per-sample output row counts in
last_result. Use get_mod_window_status() to inspect recovery/version
state.

## Details

Windows use a zero-origin grid and 0-based half-open coordinates: \[k \*
step_size, k \* step_size + window_size). Only windows containing calls
are considered. Empty genomic gaps are skipped. Width need not be
divisible by step, and step may exceed width. Calls at position zero are
retained. Window ends are not clipped because contig lengths are not
required.

These coordinates correct the legacy offset implementation. Existing
tables are not relabeled or automatically migrated. Recompute summaries
from calls to adopt the new coordinates; legacy position tables may have
lost position zero and must first be rebuilt from calls.

Persistent per-sample/chromosome prefix tables and batch checkpoints
live in the database, independently of disposable scratch. Building each
prefix is a SQL aggregation/sort that can spill under the connection
memory limit; it is subdivided into local prefix preparations covering
each output block plus its window width. For cohorts with at least 32
samples and one million input rows, a reusable sample-partitioned
Parquet layout stores only the needed input columns beside the database.
This avoids repeated cohort scans for long shared-prefix sample names.
Writer groups are bounded by engine memory; completed file chunks are
reused after size/mtime validation and travel with packed projects. No
raw cohort data enters R. An initial fingerprint scan detects changed
inputs on restart. Completed output is published by a transactional
rename.
