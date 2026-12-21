# Calculate Differential Methylation

This function calculates differential methylation between specified case
and control groups using various statistical methods. The results are
stored in a DuckDB database for further analysis.

## Usage

``` r
calc_mod_diff(
  mod_db,
  input_table = "positions",
  output_table = NULL,
  cases,
  controls,
  mod_type = "mh",
  calc_type = NULL,
  min_sites = NULL,
  min_samples = NULL,
  min_cov_sample = NULL,
  min_cov_group = NULL,
  n_cores = 1L,
  overwrite = TRUE,
  call_type = NULL,
  loci_per_batch = NULL,
  resume = TRUE,
  metadata = NULL,
  design = ~exp_group,
  contrast = "exp_groupcase",
  subject = NULL,
  subject_effect = c("fixed", "random"),
  covariates = NULL,
  sample_meta = NULL,
  eb_df_prior = 10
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

- output_table:

  Destination table name for results. If NULL, defaults to
  `paste0("mod_diff_", input_table)`.

- cases:

  A character vector containing the sample names for the case group.

- controls:

  A character vector containing the sample names for the control group.

- mod_type:

  A string indicating the type of modification to analyze. Default is
  "mh" for methylation/hydroxymethylation. Other codes include "a" for
  6mA, "17596" for inosine, and "17802" for pseudouridine. Bare numeric
  codes are automatically prefixed with "m\_".

- calc_type:

  A string specifying the statistical method to use. Options:
  `"wilcox"`, `"beta_bin"`, `"fast_fisher"`, `"r_fisher"`, `"log_reg"`,
  `"welch_t"`, `"prop_z"`, `"quasi_bin"`, `"eb_beta_bin"`. Default is
  `NULL`, in which case:

  - `"wilcox"` if both groups have \>= 5 samples

  - `"fast_fisher"` if either group has fewer than 5 samples

  **Fully in DuckDB** (closed form, no R, ignore `n_cores`): `"wilcox"`
  (rank-sum), `"welch_t"` (per-sample Welch t-test), `"prop_z"` (pooled
  two-proportion z / chi-square), and `"quasi_bin"`
  (overdispersion-corrected proportion test that approximates
  `beta_bin`). **R-backed** (per-locus statistics in R, processed one
  chromosome at a time and optionally parallelised with `n_cores`):
  `"fast_fisher"`, `"r_fisher"`, `"log_reg"`, `"beta_bin"`
  (beta-binomial likelihood-ratio test), and `"eb_beta_bin"`
  (empirical-Bayes beta-binomial). Numerical input is bounded by
  loci_per_batch and cohort size.

  `"eb_beta_bin"` is a **hybrid**: the per-locus dispersion is estimated
  by method-of-moments, shrunk toward the genome-wide median (empirical
  Bayes), and computed entirely in DuckDB SQL; the likelihood-ratio test
  then runs a logit-link beta-binomial GLM per locus in R with the
  dispersion *held fixed* at the shrunk value (only the mean
  coefficients are optimised). This stabilises small-sample inference
  relative to `"quasi_bin"` (noisy dispersion floored at 1) and
  `"beta_bin"` (dispersion estimated freely per locus), and supports
  covariate adjustment via `covariates` / `sample_meta`.

- min_sites:

  Minimum number of distinct modification sites (e.g., CpGs) required
  per sample within a window. Windows where any sample has fewer than
  this many sites with calls are dropped before testing. This filters
  out windows with poor breadth of coverage. Only applies when the input
  table contains a `num_sites` column (i.e., windows). Default is `NULL`
  (no filtering).

- min_samples:

  Minimum number of covered samples required in **each** group (case and
  control) at a locus for it to be tested. Loci below this are dropped
  *before* BH correction so they do not inflate the multiple-testing
  denominator. Loci where either group has no covered samples are always
  removed (the test is undefined there) regardless of this setting.
  Default is `NULL`, which applies only the always-on empty-group
  removal (min 1 per group).

- min_cov_sample:

  Minimum average coverage per modification site, estimated as
  `num_calls / num_sites`, required for each INDIVIDUAL SAMPLE in a
  window. Sample-window rows falling below this threshold are dropped
  before testing (other samples in the same window are unaffected). Only
  applies when the input table contains both `num_calls` and `num_sites`
  columns. Default is `NULL` (no filtering).

- min_cov_group:

  Minimum average coverage per modification site, estimated as
  `sum(num_calls) / sum(num_sites)` pooled across all samples within a
  GROUP (cases or controls), for a given window. If either group's
  pooled coverage falls below this threshold for a window, the entire
  window is dropped (all samples, both groups). Only applies when the
  input table contains both `num_calls` and `num_sites` columns. Default
  is `NULL` (no filtering).

- n_cores:

  Number of PSOCK workers for R-backed tests, default 1. Workers process
  separate chromosomes in bounded locus batches and return Parquet
  paths. The configured engine memory allowance is shared between parent
  and workers. Ignored by SQL methods.

- overwrite:

  Replace an existing output only after all tests and global correction
  succeed. FALSE rejects an existing output.

- call_type:

  Deprecated. Use input_table instead.

- loci_per_batch:

  Maximum complete loci per numerical batch. NULL (default) plans
  batches from the R memory allowance, method and observed rows per
  locus. The effective size is also capped at approximately 250000
  sample-locus rows for input with one row per sample/locus. One locus
  is never split by sample.

- resume:

  Resume a matching interrupted run. Changed inputs or parameters
  require a new output name or resume=FALSE. Recovery data live beside
  the database.

- metadata:

  Optional sample metadata for covariate/subject models; see
  calc_mod_model().

- design:

  One-sided fixed-effect formula; default ~exp_group.

- contrast:

  Coefficient name or named numeric contrast for design-aware models.

- subject:

  Optional metadata column identifying subjects.

- subject_effect:

  Fixed subject effects or random intercepts.

- covariates:

  Character vector of covariate column names to adjust for in the
  `"eb_beta_bin"` GLM (e.g. `"age"`). The full model is intercept +
  group + covariates and the null drops the group term. Values are taken
  from `sample_meta` and coerced to numeric. Default `NULL` (group-only
  test). Only valid with `calc_type = "eb_beta_bin"`.

- sample_meta:

  Data frame with a `sample_name` column plus one column per entry in
  `covariates`, giving per-sample covariate values. Required when
  `covariates` is supplied. Default `NULL`.

- eb_df_prior:

  Prior weight (pseudo-sample count) for the empirical-Bayes dispersion
  shrinkage in `"eb_beta_bin"`: \\\tilde\rho = (\hat\rho\\ s +
  \rho\_{prior}\\ d_0)/(s + d_0)\\ with \\d_0 = \\ `eb_df_prior`. Larger
  values shrink harder toward the genome-wide median. Default `10`.

## Value

Invisibly returns the updated `"mod_db"` object with `current_table` set
to the output table name and `last_result` set to a data frame preview
(head) of the result table. Retrieve the preview with
`get_mod_result(mod_db)`; retrieve the full table with
`get_mod_table(mod_db, mod_db\$current_table)`.

## Details

Samples are validated using SQL DISTINCT. A chromosome input is staged
and clustered once on disk before processing bounded complete-locus
batches. SQL methods write directly to the database; R-backed methods
collect only a batch. Chromosome staging, sorting and global BH
correction may spill under the connection memory limit. R buffers and
worker overhead are additional memory consumers. Committed locus batches
survive interruption. Parallel workers retain input Parquet and worker
databases beside the main database until success. Restart reconstructs
staging for unfinished genomic blocks but skips completed fits. Global
correction commits as a separate phase before atomic publication.

The log_reg method computes the binomial likelihood-ratio test directly
from grouped counts for an intercept-plus-group model, without iterative
GLM fits. With no design metadata it models neither covariates nor
biological overdispersion. Metadata, a non-default design, subjects or
calc_type='ebayes' dispatch to calc_mod_model(), whose covariate models
use Wald contrasts and whose empirical-Bayes mode moderates Gaussian
log-odds variances. Both paths use the bounded worker scheduler. The
beta_bin method fits complete locus batches in C++ using analytical
derivatives and R's L-BFGS-B optimizer. Its fit_status is ok, boundary,
constant, invalid_counts, missing_group, nonconverged or non_nested.
Failed fits have missing p-values; constant loci have p=1 and undefined
dispersion. Bounds remain mu in \[1e-12, 1-1e-12\] and phi in \[1e-6,
1-1e-6\].

BH correction is performed globally, after the batches have been
combined.

## Examples

``` r
if (FALSE) { # \dontrun{
# Specify the path to the database
mod_db <- system.file("my_data.mod.db", package = "ModSeqR")

# Get methylation statistics for the 'positions' input table without plotting
calc_mod_diff(
  mod_db = mod_db,
  input_table = "positions",
  cases = c("Blood1_chr21", "Blood2_chr21", "Blood3_chr21"),
  controls = c("Sperm1_chr21", "Sperm2_chr21", "Sperm3_chr21")
)
} # }
```
