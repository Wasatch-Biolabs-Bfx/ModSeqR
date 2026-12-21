# Fit covariate, subject-aware or empirical-Bayes differential models

Fit covariate, subject-aware or empirical-Bayes differential models

## Usage

``` r
calc_mod_model(
  mod_db,
  cases,
  controls,
  metadata = NULL,
  design = ~exp_group,
  contrast = "exp_groupcase",
  subject = NULL,
  subject_effect = c("fixed", "random"),
  family = c("binomial", "betabinomial", "ebayes"),
  input_table = "positions",
  output_table = "mod_model",
  mod_type = "mh",
  min_samples = 2,
  loci_per_batch = 100,
  resume = TRUE,
  reuse = TRUE,
  overwrite = TRUE,
  prior_count = 0.5,
  n_cores = 1
)
```

## Arguments

- mod_db:

  A mod_db object.

- cases, controls:

  Disjoint sample names defining exp_group (control reference).

- metadata:

  Data frame or database table with one row per sample_name and the
  design covariates. NULL creates a sample-only table.

- design:

  One-sided fixed-effect formula, default ~exp_group.

- contrast:

  Coefficient name or named numeric linear contrast on design columns.

- subject:

  Optional metadata column identifying biological subjects.

- subject_effect:

  Fixed subject effects or random intercepts. Fixed effects require a
  full-rank design; random intercepts use glmmTMB.

- family:

  binomial, betabinomial, or ebayes (moderated linear model of log2
  odds).

- input_table:

  Position/window/region counts.

- output_table:

  Named result destination.

- mod_type:

  Modification count label.

- min_samples:

  Minimum covered samples in each group.

- loci_per_batch:

  Maximum complete loci per fit batch.

- resume, reuse, overwrite:

  Recovery, validated reuse and replacement controls.

- prior_count:

  Positive pseudocount for empirical-Bayes log2 odds, default 0.5.

- n_cores:

  Requested PSOCK workers, limited by the shared resource allowance.

## Value

Invisibly mod_db, with named model results and a bounded preview.

## Details

Models execute in bounded, checkpointed complete-locus batches. Binomial
GLMs use stats::glm; beta-binomial and random-intercept models use
glmmTMB (an optional dependency). Wald contrasts test fixed effects;
singular, nonconverged, separated and non-estimable fits are marked with
missing p-values. Subject random effects do not share dispersion
estimates across loci.

The ebayes mode is a separate, unweighted linear model of
log2((modified+prior_count)/(unmodified+prior_count)). It estimates one
common inverse-chi-square variance prior from all usable loci, using
streamed moments, then moderates variances and computes t tests in a
second checkpointed pass. This is the classic non-robust, non-trend
limma-style variance moderation; it does not moderate beta-binomial
dispersion or model coverage-dependent precision. Fixed subject effects
are supported in this mode; random subject effects are not. Small-cohort
Wald and empirical-Bayes calibration needs validation for each design.
