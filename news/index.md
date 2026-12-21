# Changelog

## ModSeqR v1.3.6 Release Notes

- **Collection no longer truncates by default.** In 1.3.5,
  [`get_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_table.md)
  and `run_mod_dplyr(mode = "collect")` returned at most 100,000 rows
  unless `max_rows` was set, and only printed a message when they cut a
  result short. Code written for earlier versions silently received
  partial data (for example, a per-read summary that covered only the
  first one or two samples). The default is now `max_rows = NULL`: every
  row is returned, and a result too large for the R buffer allowance
  (`memory_mb`) still stops with an error that points to lazy access or
  [`iterate_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/iterate_mod_table.md).
  An explicit `max_rows` behaves as before.
- **[`plot_mod_cov()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_cov.md)
  gains `scale` and `count_scale`.** `scale = "log10"` (the new default,
  as in 1.3.x) bins coverage on a log scale so both the many
  low-coverage positions and the high-coverage tail are visible;
  `"linear"` gives the 1.3.5 plot and `"sqrt"` is an intermediate. The
  axis is labeled in reads on every scale, and positions with zero
  coverage, which a log scale cannot show, are reported in a message.
  `count_scale = "log10"` puts the observation counts on a log axis.
  Each scale is cached separately; existing linear caches remain valid.

## ModSeqR v1.3.5 Release Notes

This release merges the scalability foundation (developed as 2.0.0.9000
on `codex/scalability-foundation`) with the 1.3.2 work that was never
merged to `main`: the empirical-Bayes beta-binomial test and the
read-summary fixes.

### New statistical method: empirical-Bayes beta-binomial (`calc_type = "eb_beta_bin"`)

- **`calc_mod_diff(calc_type = "eb_beta_bin")`** adds an empirical-Bayes
  beta-binomial differential test, ported from the approach in
  FerruMod’s `ModDiff`. It addresses the small-sample failure modes of
  `quasi_bin` (per-locus dispersion noisy and floored at 1) and
  `beta_bin` (dispersion estimated freely per locus).
- **How it works.** Pass 1 runs in DuckDB SQL: per-locus
  method-of-moments dispersion, a genome-wide median prior, and
  shrinkage `rho~ = (rho^ * s + rho_prior * d0) / (s + d0)`
  (`d0 = eb_df_prior`, default 10). Pass 2 runs a logit-link
  beta-binomial GLM likelihood-ratio test per locus with the dispersion
  held fixed at `rho~`, so only the mean coefficients are optimised
  (box-constrained to avoid optimizer divergence at low methylation).
- **Covariate adjustment.** `covariates` (column names) and
  `sample_meta` (data frame: `sample_name` + covariate columns) fit
  intercept + group + covariates against a null that drops the group
  term. They are rejected for other `calc_type`s, which use
  `metadata`/`design` instead.
- Runs on the bounded batch scheduler: serial and `n_cores` parallel
  execution give identical results, and the shrunk dispersions are
  stored per run so an interrupted run resumes against the same values.
  Output adds `overdispersion` (`rho~`) and `coef_group`.
- Results are identical to the 1.3.2 implementation on the same data,
  with and without covariates.

### Read summaries: one row per alignment block

- [`summarize_mod_reads()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_reads.md)
  now keys reads by `sample_name`, `read_id`, `chrom` and, when present,
  `flag`. A chimeric read’s primary and supplementary alignments, or two
  blocks on one chromosome, were previously averaged into a single row
  spanning unrelated loci. `alignment_chromosomes` still reports how
  many chromosomes the whole read touched.
- Read summaries created by earlier versions are not reused, because the
  output semantics changed.
- The region-boundary and cross-sample `read_id` defects fixed in 1.3.2
  do not occur in the rewritten summarizer (it uses a half-open region
  semi-join and keys by sample); the 1.3.2 regression tests are kept to
  guard them.

### Scalability foundation

- Bound database creation and imports to 32-file batches by default.
  Disable external-file and Parquet-metadata caching on the private
  build connection, checkpoint imported batches, and infer table types
  from bounded header checks. Standard CH3 files use a declared
  name-keyed reader schema; legacy numeric types retain widening and
  name matching.

- Add `make_mod_db(checksum = FALSE)` to skip the extra source checksum
  read while retaining ordinary size/mtime checks. Checksum verification
  and verified relocation require a stored baseline; explicitly
  accepting sources can establish one.

- Revalidate reader schemas when adding or refreshing external files,
  and bypass cached buffers when explicitly accepting changed source
  contents.

- Qualify external-drive spill and a newly generated 200-vs-200 fragment
  cohort over 20 Mb (1.56 billion calls), including exact beta-binomial
  recovery after a hard crash. Add 525,000-locus statistical simulations
  and independent numerical references. Document assumption-dependent
  false-positive inflation and an unresolved near-zero-dispersion
  optimizer defect; see
  `review/scalability/DENSE_COHORT_CALIBRATION.md`. Statistical
  algorithms and automatic test selection are unchanged.

- Assign differential groups through a small lookup relation, avoiding
  per-row CASE/IN string comparisons across hundreds of sample labels
  while retaining case precedence and duplicate-row semantics.

- Use reusable, sample-partitioned Parquet input layouts for window
  cohorts with at least 32 samples and one million rows. Copy only
  needed columns, size writer groups from engine/thread/row-width
  estimates, recover completed chunks, and protect active layouts from
  pruning. This avoids repeated full-cohort scans when sample names
  share the eight-byte prefixes used in string zonemaps. Packed projects
  retain these layouts.

- Let the configured WAL threshold checkpoint windows instead of forcing
  a checkpoint after every sample/chromosome. Rows and batch markers
  still commit atomically. Include QC distribution caches in explicit
  cache pruning.

- Format large automatic/manual window batch sizes as integer SQL
  literals. Scientific notation previously changed integer division to
  floating point and could fail when constructing the batch directory.

- Persist full-data QC distributions and reuse them after validating the
  measured column. An explicit immutable `cache_version` enables reuse
  without scanning input values; random `max_rows` samples remain
  uncached. The QC wrapper shares these options through
  `distribution_cache` and `cache_version`.

- Reduce simple pooled logistic, Fisher and two-proportion tests to
  sufficient counts before disk staging and batch sorting. New parallel
  pooled runs also export compact counts, while older unfinished
  transfers retain their original format. Preserve sample-level models,
  coverage filters, reporting fractions and global BH correction.

- Prepare position-summary blocks directly from each sample’s immutable
  external CH3 files after verifying the canonical source view. This
  avoids binding hundreds of unrelated Parquet branches per block;
  custom views keep their original behavior.

- Use native dense matrix kernels for exact QC: Apple Accelerate on
  macOS and the R-linked BLAS elsewhere. Expose the backend in resource
  diagnostics; `MODSEQR_USE_R_BLAS=1` selects the R backend when
  installing from source on macOS. No global R configuration changes are
  made.

- Include registered statistical worker PIDs in aggregate memory checks,
  even after the operating system reparents workers. Reuse
  checkpoint-owned preparation table names after hard crashes and skip
  finished statistical preparation blocks on resume.

- Validate whole-genome logistic/exact-QC execution at 200 and 400
  synthetic samples, chromosome-scale windows/beta-binomial fitting, and
  low-memory spill/recovery. These are replicated engineering cohorts,
  not independent-donor qualification; see
  `review/scalability/STRESS_QUALIFICATION.md`.

- Size statistical and exact-QC batches from method-specific working
  memory, complete-locus row counts and temporary vectors. Account for
  duplicate cells and variable-length keys; expose recent estimates in
  `get_mod_resources()$batch_plans` and persist statistical batch
  boundaries for restart safety. Manual batch limits remain available.

- Plan window batches from peak local position density and the actual
  DuckDB memory allowance. Use 10 Mb preparation blocks by default;
  choose the R allowance automatically from available memory, capped at
  1 GB. Existing interrupted runs require their original resource/batch
  settings when resuming after this default change.

- Transfer numeric beta-binomial observations and locus keys separately;
  remove R sorting/grouping copies. Aggregate exact-QC blocks once, use
  direct coordinate ranges, and share computed correlation/PCA state in
  the QC wrapper. Replace per-position-block forced checkpoints with
  size-triggered DuckDB checkpoints; committed rows and job markers
  remain durable in the local WAL.

- Preserve external-source manifest validation when DuckDB regroups
  UNION ALL views after reopening. Avoid unnecessary full-call
  fingerprints for new jobs while retaining verified reuse/resume
  compatibility with older content-signature checkpoints. Actual view
  edits still require full-content validation.

- Share memory allowances across engines and workers; add genomic
  preparation blocks, local window prefixes and narrow global BH
  correction.

- Add durable read layouts, annotation-aware read summaries, unique
  inside-region CpG voting, and dependency-aware named results,
  filter/trim blocks and partitioned CSV/Parquet exports.

- Add explicit independent-sample adaptive discovery with CpG boundary
  refinement and fresh final region counts.

- Add project pack/open, existing-database external conversion,
  incremental samples, per-sample position reuse, safe owned-artifact
  pruning and Parquet layout probes.

- Add covariate contrasts, fixed/random subject effects and a two-pass
  global empirical-Bayes mode on the bounded worker scheduler. Optional
  glmmTMB supports beta-binomial covariates and random-intercept count
  models.

- Add exact all-locus correlation/PCA with checkpointed sample-matrix
  state. Default R collection is capped at 100,000 rows; lazy and
  iterative access process full results. See
  `review/scalability/SIX_AREA_IMPLEMENTATION.md` for migration and
  validation limits.

- Default to external CH3 views with explicit sample-file pruning,
  immutable-source manifests, checksum verification/relocation and
  opt-in materialized storage. Reject nonempty import destinations.

- Reuse validated position/window/region summaries and shared
  raw-to-position caches. Preserve prior versions; track managed
  dependency staleness and expose
  [`get_mod_run_status()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_run_status.md).

- Resume statistical locus batches, durable parallel workers and
  transactional global correction after interruption. Commit results
  with job markers; retain previous output until success.

- Aggregate QC distributions and CH3 coverage in SQL. Share
  deterministic, memory-budgeted locus panels across correlation/PCA.
  Preserve missingness, expose PCA imputation policy and honor
  `plot=FALSE`. Case/control density now uses a bounded SQL histogram.
  See `review/scalability/STORAGE_RECOVERY_QC.md` for migration details.

- Compute `log_reg` from SQL-aggregated group counts and a vectorized
  binomial likelihood-ratio calculation; remove two iterative GLM fits
  per locus.

- Fit `beta_bin` batches in C++ using R’s L-BFGS-B optimizer, analytical
  gradients, cached likelihood constants and per-fit workspace release.
  Add `lrt_stat`, `fit_status`, `null_convergence` and `alt_convergence`
  to beta-binomial results; failed fits have missing p-values, and
  constant loci have p=1 with undefined dispersion. Numerical
  differences within optimizer tolerances are expected. The asymptotic
  test and parameter bounds are retained.

- Source installation now requires Rcpp and a C++17 compiler. The R
  function signatures and bounded differential scheduler are unchanged.

- Replace offset expansion with cumulative-count endpoint windows, one
  sample/chromosome at a time. Output batches commit with durable
  recovery state; interrupted runs can resume within chromosomes. Add
  [`get_mod_window_status()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_window_status.md).

- Use corrected zero-origin, 0-based half-open windows; include position
  zero in positional/regional summaries. Existing analyses require
  explicit recomputation from calls; see
  `review/scalability/MIGRATION.md`.

- Accept reusable position-count input for windows. `batch_size` now
  bounds output windows per SQL batch. Previous window outputs are
  preserved when replaced.

- Batch all differential methods by complete loci. SQL methods insert
  directly; R methods collect bounded inputs. Parallel workers return
  Parquet paths and receive explicit shares of the engine budget. Retain
  global BH correction and atomically publish successful comparisons.

- Validate sample names with SQL DISTINCT, fix the logistic null design,
  map imported CH3 files by unique full paths, support missing read
  positions, and count CpG identities across chromosomes.

- Default to approximately 50% RAM and at most four threads; put scratch
  beside the database, with an explicit override. Fix missing
  CPU-detection handling and connection finalizer ownership.

- Preserve complete read IDs by default and group reads by sample/read
  identity.

- Repair named-table propagation through
  [`run_mod_analysis()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/run_mod_analysis.md),
  make complete CSV export opt-in, and use adjusted p-values for
  significant exports.

- Stop deleting arbitrary `temp*` user tables during cleanup.

- Add regression coverage for exact counts, sparse grids,
  restart/rollback, input-change rejection, complete-locus batching,
  custom names, imports and connection lifetime.

Qualification limits and remaining work are recorded in the scalability
reports under `review/scalability/`; synthetic replicated cohorts test
execution capacity and do not establish scientific calibration or
independent-donor throughput.

## ModSeqR v1.3.1 Release Notes

------------------------------------------------------------------------

### Plot fix

- **[`plot_mod_diff()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_diff.md)
  is now FDR-aware.** The volcano plots raw `-log10(p_val)`, which
  always looks “significant” because ~5% of windows clear raw p by
  chance. When the table has a `p_adjust` column, the plot now adds a
  subtitle stating how many windows are significant at `fdr_cutoff`
  (default 0.05) and, if any pass, a dashed red line at the
  corresponding raw-p level. This stops the volcano from implying
  genome-wide signal that does not survive multiple-testing correction
  (e.g. the beta_bin AD-only result: “0 … significant at FDR \< 0.05”).

------------------------------------------------------------------------

## ModSeqR v1.3.0 Release Notes

------------------------------------------------------------------------

### New statistical methods (calc_mod_diff)

- **`calc_type = "welch_t"`** — Welch’s (unequal-variance) t-test on
  per-sample modification fractions, computed entirely in DuckDB.
  Per-sample (no pseudoreplication); the t statistic is mapped to a
  normal deviate via the Wallace approximation. Validated against
  `t.test` (cor 1.000, max \|Δp\| ~3e-4).
- **`calc_type = "prop_z"`** — pooled two-proportion z / chi-square
  test, fully in DuckDB. Fast; pooled, so it shares Fisher’s
  read-as-observation caveat. Matches `chisq.test(correct = FALSE)` to
  ~1e-5.
- **`calc_type = "quasi_bin"`** — closed-form, fully-in-DuckDB
  overdispersion- corrected proportion test (quasi-likelihood /
  Rao-Scott): a pooled-count z deflated by sqrt(Pearson dispersion,
  floored at 1). Approximates the exact `beta_bin` LRT without per-locus
  optimisation (cor ~0.99 with `beta_bin` on test data); use it as a
  fast screen and `beta_bin` for final small-sample inference. Reports
  the estimated `overdispersion` per locus.

### Parallelism

- **`calc_mod_diff(n_cores = )`** parallelises the R-backed tests
  (`fast_fisher`, `r_fisher`, `beta_bin`, `log_reg`) across cores.
  Because this DuckDB build locks a `.mod.db` exclusively even for
  read-only access, the parent exports the labelled input to a
  chromosome-partitioned Parquet dataset (one scan) and each PSOCK
  worker reads one chromosome’s partition through its own in-memory
  DuckDB, tests it, and returns the compact result. Output is identical
  to the serial path (verified bit-for-bit). Default `n_cores = 1`
  (serial). The in-DuckDB tests (`wilcox`, `welch_t`, `prop_z`,
  `quasi_bin`) ignore `n_cores`.

------------------------------------------------------------------------

## ModSeqR v1.2.3 Release Notes

------------------------------------------------------------------------

### Bug fixes

- **BH correction no longer mislabels NULL p-values as maximally
  significant.** The in-DuckDB BH step wrapped p-values in
  `GREATEST(p_val, dbl_min)`, but DuckDB’s `GREATEST` skips NULLs, so
  any locus with a NULL p-value (e.g. a degenerate rank-sum where a
  group has no covered samples) was coerced to `dbl_min` (2.2e-308) —
  i.e. flagged the *most* significant. NULL p-values are now preserved
  through ranking, the BH denominator (`COUNT(p_val)`), and the output:
  such loci keep NULL for both `p_val` and `p_adjust`.

### New features

- **`calc_mod_diff(min_samples=)` coverage filter.** Drops loci with
  fewer than `min_samples` covered samples in either group *before* BH
  correction, so under-powered loci don’t inflate the multiple-testing
  denominator. Loci where a group has zero covered samples are now
  always removed (the test is undefined there), independent of
  `min_samples`.

------------------------------------------------------------------------

### Performance & Memory

- **`wilcox` now streams per chromosome again** — the single
  full-dataset CTE (v1.2.1) ranked the entire genome-wide window table
  in one DuckDB query, which spilled tens of GB and could exhaust memory
  on large cohorts.
  [`calc_mod_diff()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md)
  now routes `wilcox` through `.calc_diff_stream_by_chrom()` like the
  other R-backed methods: each chromosome’s rank-sum is computed in
  DuckDB and its compact per-window result appended before the next
  chromosome is read, bounding peak memory to a single chromosome.
  Results are identical — ranking partitions by the locus (chrom, start,
  end), so no window spans chromosomes.

------------------------------------------------------------------------

## ModSeqR v1.2.1 Release Notes

------------------------------------------------------------------------

### Performance & Memory

- **DuckDB spill-to-disk now configured at connection time** —
  `memory_limit` (75% of RAM) and `temp_directory` are set via the
  `config=` parameter to `duckdb()` before any query runs, ensuring
  spill-to-disk is always active as a backstop for large datasets.

- **Per-chromosome loops removed from `fast_fisher` and `r_fisher`** —
  previously these methods iterated one chromosome at a time,
  accumulating 25+ DuckDB round-trips and one `CHECKPOINT` per
  chromosome. Replaced with a single SQL conditional aggregation over
  the full dataset; DuckDB aggregates into a compact pivoted frame (one
  row per locus) before anything enters R.

- **Per-chromosome loop removed from `wilcox`** — reverted to a single
  CTE over the full dataset, letting DuckDB parallelize across all
  chromosomes at once. Spill-to-disk handles datasets that exceed RAM
  within a single query.

------------------------------------------------------------------------

## ModSeqR v1.2.0 Release Notes

------------------------------------------------------------------------

### Bug Fixes

- **`log_reg`** — Fixed two pre-existing bugs: coverage was incorrectly
  computed as `num_calls + mod_counts` instead of `num_calls`, and a
  dead code block referenced a removed `ref_position` column. The
  likelihood-ratio test is also corrected to properly compare
  intercept-only vs. intercept+group models.
- **`get_mod_*` functions** — Now consistently return data objects
  rather than `mod_db` objects.

------------------------------------------------------------------------

### Performance & Memory

Several functions could exhaust available RAM on large datasets due to
missing DuckDB disk-spill configuration and the use of temporary tables
that cannot be paged to disk. The following functions have been fixed:

`summarize_mod_positions` · `summarize_mod_windows` ·
`summarize_mod_regions` · `filter_mod_table` · `collapse_mod_windows` ·
`classify_mod_reads` · `calc_mod_diff`

Key changes: - DuckDB temp directory, memory limit, and thread pragmas
are now set consistently so spilling to disk works as intended - All
staging tables converted from `TEMP` to persistent (DuckDB can only page
persistent tables to disk) - Processing is chunked one chromosome at a
time with a `CHECKPOINT` after each sample - BH p-value adjustment and
result sorting in `calc_mod_diff` are now performed entirely in DuckDB
using window functions — previously these pulled the full result set
into R

------------------------------------------------------------------------

### New Features

- **`wilcox` fully in SQL** — The Wilcoxon rank-sum test now runs
  entirely inside DuckDB using window functions for midranks and tie
  correction. No locus-level data enters R memory regardless of dataset
  size. Note: uses the normal approximation with continuity correction
  (`exact=FALSE, correct=TRUE`), which is equivalent to R’s behavior
  when ties are present.
- **[`get_mod_result()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_result.md)**
  — New getter function that retrieves the most recent computed result
  from a `mod_db` object, allowing results to be captured mid-pipe
  without breaking the chain.
- **[`peek_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/peek_mod_table.md)**
  — New convenience function to preview a table without leaving the
  pipeline.
- **[`get_mod_tablelist()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_tablelist.md)**
  — New convenience function to list all tables in the database.

------------------------------------------------------------------------

### Other Changes

- **`beta_bin`** — Still requires R for MLE fitting
  ([`stats::optim()`](https://rdrr.io/r/stats/optim.html)), but now
  fetches only the columns needed for the likelihood-ratio test and
  processes one chromosome at a time to cap peak memory usage. See
  documentation for guidance on when to prefer `fast_fisher` or `wilcox`
  on memory-constrained hardware.
- **Parameter naming** — Standardized to `input_table` / `output_table`
  across all pipeline functions. Previous parameter names are retained
  as deprecated aliases and will warn on use.
- **`last_result` slot** — All pipeline functions now populate
  `mod_db$last_result` with a preview of their output, accessible via
  [`get_mod_result()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_result.md).
- **Maintainer** — Updated to Wasatch Biolabs.

------------------------------------------------------------------------

### Tests

Replaced the stale `MethylSeqR`/`ch3_db` test suite with 53 new tests
covering `calc_mod_diff` (all five calc types including SQL wilcox
correctness), `filter_mod_table`, and `collapse_mod_windows`.
