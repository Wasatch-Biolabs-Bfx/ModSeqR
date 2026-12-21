# Perform PCA on Methylation Data

This function performs Principal Component Analysis (PCA) on methylation
(or other) data retrieved from a DuckDB database. It aggregates the
chosen value column based on the specified input table and prepares it
for PCA analysis.

## Usage

``` r
plot_mod_pca(
  mod_db,
  input_table = "positions",
  value = mh_frac,
  save_path = NULL,
  max_rows = NULL,
  call_type = NULL,
  max_loci = 10000,
  memory_mb = NULL,
  seed = 1,
  panel = NULL,
  plot = TRUE,
  missing = c("mean", "complete"),
  components = 10,
  mode = c("panel", "exact")
)
```

## Arguments

- mod_db:

  A list containing the database file path. This should be a valid
  "mod_db" class object.

- input_table:

  A string representing the name of the table in the database from which
  to pull the data. Default is `"positions"`. Required columns:
  `sample_name`, `chrom`, `start`, `end`.

- value:

  Column to use as the measurement for PCA (e.g., \`mh_frac\`,
  \`m_frac\`). Accepts a bare column name or a single string. Default:
  \`mh_frac\`.

- save_path:

  Path to save the plot (e.g., .pdf or .png). If NULL, the plot is not
  saved.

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

- plot:

  Whether to draw the PCA plot; default TRUE.

- missing:

  Missing-value policy: mean imputation (default) or complete loci.

- components:

  Maximum principal component scores to retain; default 10.

- mode:

  Panel (default) or exact all-locus streaming Gram-matrix PCA. Exact
  mode returns sample scores and variances, without feature loadings.

## Value

Invisibly returns the `"mod_db"` object with `last_result` set to a
named list with elements `pca` (a decomposition; exact mode omits
feature loadings) and `scores` (a data frame of PC coordinates per
sample). Retrieve with `get_mod_result(mod_db)`. Also prints the PCA
panel size and imputation count. The result also records panel
provenance and missing-value policy; the plot is optional.

## Details

A persistent deterministic panel selects whole loci across samples
before values enter R. Duplicate cells are averaged in SQL. Mean
imputation retains loci observed in at least two samples and fills
missing cells with the locus mean; complete-case mode retains only loci
observed in every sample. Sample-wise standardization across loci
preserves the previous implementation, followed by PCA on the transposed
matrix. Only the requested leading scores are retained.

## Examples

``` r
if (FALSE) { # \dontrun{
# Default (mh_frac)
plot_mod_pca(mod_db)
# Use m_frac instead
plot_mod_pca(mod_db, input_table = "regions", value = m_frac)
# Or as a string
plot_mod_pca(mod_db, input_table = "windows", value = "m_frac")
} # }
```
