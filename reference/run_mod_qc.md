# Quality Control Wrapper for Methylation Data

This function serves as a wrapper for various quality control analyses
on methylation data. It sequentially calculates coverage statistics,
modification statistics, correlation analysis, and performs principal
component analysis (PCA).

## Usage

``` r
run_mod_qc(
  mod_db,
  call_type = "positions",
  plot = TRUE,
  max_rows = NULL,
  value = m_frac,
  input_table = call_type,
  max_loci = 10000,
  memory_mb = NULL,
  seed = 1,
  missing = c("mean", "complete"),
  mode = c("panel", "exact"),
  distribution_cache = TRUE,
  cache_version = NULL
)
```

## Arguments

- mod_db:

  A database connection or object containing methylation data.

- call_type:

  A character string indicating the type of call to retrieve data (e.g.,
  "positions", "regions").

- plot:

  Logical; whether to generate plots. Defaults to TRUE.

- max_rows:

  Legacy alias for max_loci; now selects complete shared loci, not rows.

- value:

  Column to use for analyses that take a value input (e.g.,
  correlations/PCA). Accepts a bare column name or a string. Default:
  m_frac.

- input_table:

  Named source table; defaults to call_type. Raw calls use a validated
  position cache. Correlation and PCA share one panel.

- max_loci:

  Maximum shared loci in the deterministic QC panel; default 10000.

- memory_mb:

  R matrix planning allowance in MB; lowers the locus limit for large
  cohorts. NULL uses the configured r_mb allowance. Includes
  conservative buffer estimates, not a process RSS cap.

- seed:

  Finite seed for deterministic SQL locus selection; default 1.

- missing:

  PCA missing-value policy: mean (default) or complete.

- mode:

  Panel (default) or exact all-locus correlation/PCA.

- distribution_cache:

  Cache full-data coverage/modification summaries. Default TRUE.

- cache_version:

  Optional immutable version for distribution inputs; see
  plot_mod_cov(). NULL validates content. Does not bypass
  correlation/PCA validation.

## Value

Invisibly, mod_db with last_result containing coverage, modification,
correlation, PCA and shared panel information. Distribution statistics
use all rows by default; only correlation and PCA use the bounded locus
panel.

## Examples

``` r
if (FALSE) { # \dontrun{
mod_db <- system.file("my_data.mod.db", package = "ModSeqR")
run_mod_qc(mod_db, call_type = "positions") # uses m_frac
run_mod_qc(mod_db, call_type = "regions", value = mh_frac) # use mh_frac
} # }
```
