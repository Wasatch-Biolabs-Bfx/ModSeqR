# Correlation Matrix of Modified Sequence Data

This function calculates and optionally plots a correlation matrix for
methylation or other modification fraction data from genomic positions.
It supports position-based, region-based, and window-based calls and
provides visualization using ggplot2.

## Usage

``` r
calc_mod_samplecor(
  mod_db,
  input_table = "positions",
  value = mh_frac,
  agg_fun = mean,
  plot = TRUE,
  save_path = NULL,
  plot_sample_order = NULL,
  plot_title = "Sample Correlation Matrix",
  max_rows = NULL,
  call_type = NULL,
  max_loci = 10000,
  memory_mb = NULL,
  seed = 1,
  panel = NULL,
  mode = c("panel", "exact")
)
```

## Arguments

- mod_db:

  A string. The path to the database containing ch3 files from nanopore
  data.

- input_table:

  A string specifying the name of the table in the database from which
  to pull the data. Default is `"positions"`. Required columns:
  `sample_name`, `chrom`, `start`, `end`.

- value:

  Column in the table to use as the measurement (e.g., mh_frac, m_frac).
  Accepts a bare column name or a string. Default: mh_frac.

- agg_fun:

  Function used to aggregate when multiple rows map to the same cell
  during pivot (e.g., duplicates in regions or windows). Supported:
  mean, median, min, max, sum; aggregation occurs in SQL. Default: mean.

- plot:

  Logical. If TRUE, plot a correlation heatmap. Default: TRUE.

- save_path:

  Optional file path to save the plot.

- plot_sample_order:

  Optional character vector setting sample order in the heatmap.

- plot_title:

  Title for the heatmap.

- max_rows:

  Legacy alias for max_loci; now selects complete shared loci, not rows.

- call_type:

  Deprecated. Use `input_table` instead.

- max_loci:

  Maximum shared loci in the deterministic QC panel; default 10000.

- memory_mb:

  R matrix planning allowance in MB; lowers the locus limit for large
  cohorts. NULL uses the configured r_mb allowance. Includes
  conservative buffer estimates, not a process RSS cap.

- seed:

  Finite seed for deterministic SQL locus selection; default 1.

- panel:

  Optional precomputed panel returned internally by the QC wrapper. A
  supplied panel must match input_table and value.

- mode:

  Panel (default) or exact all-locus streaming sufficient statistics.

## Value

Invisibly returns the `"mod_db"` object with `last_result` set to the
numeric correlation `matrix`. Retrieve it with `get_mod_result(mod_db)`
or `mod_db$last_result`. Also prints the matrix and (optionally) a
ggplot heatmap.

## Details

A persistent panel selects whole loci shared across samples. SQL
aggregation bounds transfer to at most samples times selected loci.
Missing values remain NA for positions, windows and regions. Pearson
correlations use \`use = "pairwise.complete.obs"\`. The \`value\` column
controls which measurement is used.

## Examples

``` r
if (FALSE) { # \dontrun{
# Use mh_frac (default)
calc_mod_samplecor(mod_db = "my_data.mod.db", input_table = "positions")
# Use m_frac
calc_mod_samplecor(mod_db = "my_data.mod.db", input_table = "regions", value = m_frac)
# Or as a string
calc_mod_samplecor(mod_db = "my_data.mod.db", input_table = "windows", value = "m_frac")
} # }
```
