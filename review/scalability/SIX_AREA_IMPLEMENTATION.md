# Scalability implementation: remaining areas 1–6

This milestone implements the six requested engineering areas. It does not establish that a human whole-genome 100-vs-100 experiment fits a particular runtime: real-data qualification is still required. The reference machine is the user's 24 GB, eight-core M3 MacBook Air, with substantial disk space.

## Resource and execution changes

`configure_mod_resources()` sets a shared allowance for this R session and its workers. Defaults use 75% of detected effective memory, with two thirds reserved for DuckDB engines. Detection considers physical RAM, cgroup limits and Slurm memory settings. Each registered engine, including private import/QC engines, shares that allowance; user-specified engine limits can lower its share. `get_mod_resources()` exposes configured memory, process-tree RSS and engine spill quotas.

This is admission planning plus checks at batch boundaries, **not an OS-enforced RSS cap**. DuckDB allocations outside its managed buffer pool, R, model libraries, operating-system caching and unrelated processes still matter. Separate R sessions require scheduler/container limits for collective enforcement. A large single query can exceed a boundary-time estimate before the next check. Each engine has a configurable spill quota; durable recovery data are separate from scratch spills.

Positions commit sample/chromosome/genomic blocks. Windows construct local prefix sums for each output block plus the window width, avoiding a chromosome-wide prefix sort. The genomic-span allowance further caps windows per batch. Sample-coverage helper columns are removed before defining locus keys, so coverage filtering cannot accidentally split one locus by coverage value. Statistical preparation and worker input exports now use genomic blocks; complete loci stay together across all selected samples. Global BH correction sorts distinct p-values and counts, then joins the adjustment back to the wider results. It preserves tied-p-value behavior and a global tested-locus denominator.

There are deliberately different checkpoint units:

| Operation | Durable unit |
|---|---|
| Positions | Sample, chromosome, genomic span |
| Windows | Output-window block; local prefix includes its width |
| Annotated regions | Sample and annotation-start block; long annotations may span more bases |
| Numerical tests | Complete-locus batch within a genomic block |
| Worker input | Chromosome/genomic Parquet block with checksum |
| Read summaries and classification | Sample/read-hash partition |
| Filter/trim | Genomic block for row-local expressions when chromosome/start columns exist; global window expressions run once |
| Collapse and adaptive boundary merge | Chromosome |
| Arbitrary dplyr compute | Entire SQL query; arbitrary global expressions cannot safely be split by assumption |
| Export | Requested column partition; single-file exports have one unit |
| Exact correlation/PCA | Genomic block of sufficient statistics |
| Empirical Bayes | First-pass locus batches, then second-pass p-value batches |

## Named results, lineage and bounded access

Managed producers publish only after successful staging and retain previous versions. They record input fingerprints, parameters and dependencies, including reference annotations and design metadata. Changes mark downstream results stale; they do not delete or silently recompute old analyses. A stale cache can be reused only when its scoped input, parameters and output still validate. Cache-union views propagate lineage to their component sample caches. Explicit table removal records removed outputs; arbitrary SQL conservatively marks managed outputs stale unless `affected_tables` is specified.

`get_mod_table()` and collecting `run_mod_dplyr()` now default to **100,000 rows**, announce truncation, and estimate R buffer size before transfer. This is a first-row limit, not random sampling. Use column projection, a lazy relation, or `iterate_mod_table()` to process the entire result. Iteration estimates the largest scalar/string row before opening its cursor and caps fetch size. The callback must not query that same connection while the cursor is open and must manage anything it retains. `max_rows=NULL` removes only the row limit; `allow_large=TRUE` explicitly bypasses the collection-memory check.

External `calls` remains an immutable source view. Filtered/transformed raw calls need a named output. This prevents source-manifest fingerprints from silently describing a different materialized `calls` table.

Exports support CSV, Parquet, projections, row-group targets and column partitions. Part files are checksummed and resumed. Publication uses a sibling staging directory; replacement preserves a sibling previous version. Existing output is rejected unless `overwrite=TRUE`. Keep export staging beside its target when resuming; project packaging does not copy unrelated external export destinations.

## Adaptive regions

`discover_mod_regions()` uses explicit discovery cases and controls for coarse effect screening, then evaluates individual CpG effects inside candidate spans. It splits opposite or insufficient effects, applies a maximum gap and minimum CpG count, and returns observed-CpG boundaries. The evidence table retains per-site effects and group coverage. No CpG-density heuristic is used. The coarse width/step, coarse effect threshold and fine effect threshold are user choices, not universally optimized biological constants.

Edges are labeled `observed_cpg_extent`: positions between observed anchors remain unresolved. This simple refinement can fragment noisy stretches and may need tuning for a specific assay. It improves grid resolution without claiming base-level information at unobserved positions.

If independent test cases and controls are supplied, the function re-summarizes unique inside-region position counts for those samples, tests those final regions and applies global correction across them. Discovery samples and test samples must have disjoint names. **Biological independence remains the caller's responsibility**: subject replicates cannot be split across discovery and testing. Without independent test samples, the output is discovery evidence, not region-level significance. For externally defined boundaries, use `summarize_mod_regions()` and the selected final model directly.

## Fragment evidence and classification

`classify_mod_reads()` now requires raw calls. Whole-read methylation fractions cannot recover which CpGs lie inside a region. When `query_kmer` is present, only `CG` rows vote; when absent, the input is assumed to represent CpGs. Only m, h and unmodified (-) calls are informative.

Complete sample/read identities share a reusable disk read-hash layout. Within each region, duplicate observations at a CpG are averaged, the fragment's inside-region fraction is compared with case/control reference fractions, and the region vote is retained in `<output>_evidence`. Region votes map back to unique CpGs before combining them, so overlapping annotations cannot multiply votes. Outside-region CpGs do not vote. Every input fragment gets one label, including unknown for no evidence, inadequate votes, multiple-chromosome alignments or conflicting overlaps. The default also labels any mixture of case/control votes unknown; `conflict='majority'` explicitly permits a majority across noncontradictory CpGs.

These rules are tested for membership, duplication, conflicts and recovery. They are not yet calibrated as a cfDNA classifier on real labeled fragments.

## Storage lifecycle

External CH3 remains the default. After upgrading an older external manifest, `refresh_mod_sources(db)` re-registers the canonical view and verifies source checksums once. Canonical views can use manifest fingerprints; manually edited or older unregistered views use a full-content fingerprint so edits cannot silently reuse stale caches. The new lifecycle helpers are:

- `convert_mod_storage()`: writes sorted projected per-sample Parquet from an existing materialized `calls`, verifies all rows, then replaces it with a source view while preserving the old table. Conversion requires temporary space for both representations. Dropping the old table later does not guarantee immediate DuckDB file shrinkage.
- `add_mod_samples()`: validates and registers named immutable files using the existing projection/filter settings. Duplicate paths are rejected. Adding shards to an existing sample requires `append_to_samples=TRUE`.
- Position caches are now per sample. Cohort additions can reuse unchanged sample counts across later windows and annotations.
- `pack_mod_project()` / `open_mod_project()`: create and open a portable directory containing the database, source files, statistical recovery files and read layouts. Sources are checksummed and relinked; recovery paths are rebased. Use an idle project with no concurrent analyses. Scratch spills are excluded.
- `prune_mod_storage()`: defaults to a deletion plan. `execute=TRUE` deletes explicitly catalog-owned artifacts. Options include previous versions, unused managed caches and reusable read layouts. Live dependencies and failed jobs are preserved. Read layouts are not pruned while any generic run is running or failed. Source CH3 files are never deleted. Pruning follows managed dependencies; custom workflows must declare additional dependencies and inspect the returned plan.
- `make_mod_archive()` exposes row-group and shard-size targets. Conversion writes chromosome/start-sorted files. `benchmark_mod_layout()` compares row-group targets on a specified sample/genomic slice, checks counts and reports bytes and write/query times. Its interval-query timing uses the operating-system cache; it is not a cold-storage benchmark.

Read-oriented layouts intentionally create a **projected reusable disk copy** to cluster complete reads. Packaging and materialized-to-external conversion also copy data by explicit request. The normal external CH3 import path does not duplicate raw calls into DuckDB.

## Models and exact QC

`calc_mod_model()` provides explicit sample metadata, fixed-effect formulas, named coefficient or linear contrasts, fixed subject effects, and random subject intercepts. It validates cohort metadata and full design rank before execution; per-locus missingness can still make a fit unestimable, which is recorded. Model outputs include status, diagnostic text, estimate, standard error and global BH adjustment.

- Binomial covariate models use `stats::glm()`.
- Beta-binomial covariate models and random-intercept count models use the optional `glmmTMB` package and its compiled TMB backend. They use the same resource-budgeted worker scheduler as the two-group models. Small-design Wald tests need assay-specific calibration. Dispersion is reported as intraclass correlation, `1/(1+sigma(fit))`; it is not glmmTMB's raw precision parameter. See the [glmmTMB model reference](https://glmmtmb.github.io/glmmTMB/reference/glmmTMB.html) and [dispersion definitions](https://glmmtmb.github.io/glmmTMB/reference/sigma.glmmTMB.html).
- `family='ebayes'` fits unweighted Gaussian linear models of log2 modified/unmodified odds with a pseudocount. It estimates one global inverse-chi-square variance prior from streamed first-pass moments, then moderates variances and computes bounded second-pass t tests. This is classic non-robust, non-trend limma-style variance moderation, **not beta-binomial dispersion moderation**. Fixed subject effects are supported. Variances are floored at 1e-12 for prior estimation; limma uses a median-relative floor, so degenerate-variance behavior is intentionally not identical. With unequal residual degrees of freedom this uses the classic moment estimator, whereas current limma can choose a newer unequal-df estimator. See [limma](https://bioconductor.org/packages/release/bioc/html/limma.html).

`calc_mod_diff()` retains its fast direct two-group logistic likelihood-ratio and compiled beta-binomial paths. Metadata, subject effects, a nondefault formula, or `calc_type='ebayes'` dispatch to the explicit model API. Coverage filters for those models should be applied to a named input first. `n_cores` controls resource-budgeted parallelism for both model paths; empirical-Bayes priors and correction are computed globally after combining first-pass fits.

Correlation, PCA and the QC wrapper accept `mode='exact'`. Exact mode traverses all loci while keeping only complete-locus buffers and sample-by-sample sufficient statistics in R. Missing values use pairwise-complete correlation and explicit PCA mean-imputation or complete-locus policy. PCA preserves the package's sample-wise normalization and returns exact sample scores/variances from the Gram matrix, without feature loadings. State and genomic-block completion commit together. Memory still grows quadratically with sample count, which is checked against the requested matrix allowance.

## Examples

```r
configure_mod_resources(total_memory='18GB', r_mb=256,
                        block_bp=100000, spill_limit='500GB')
db <- connect_mod_db('study.mod.db', threads=4)
get_mod_resources()

add_mod_samples(db, c(new_case='new_case.ch3', new_control='new_control.ch3'))
db <- summarize_mod_windows(db, output_table='coarse',
                            window_size=1000, step_size=250)

# Explicit independent discovery and final inference cohorts.
db <- discover_mod_regions(db,
  discovery_cases=discovery_case_names,
  discovery_controls=discovery_control_names,
  test_cases=test_case_names, test_controls=test_control_names,
  output_table='candidate_regions')

# A separate prespecified-region analysis with covariates and repeated subjects.
db <- calc_mod_model(db, cases=case_names, controls=control_names,
  metadata=sample_metadata, design=~exp_group+age+batch,
  subject='subject_id', subject_effect='random', family='betabinomial',
  input_table='prespecified_region_counts', output_table='adjusted_regions')

run_mod_qc(db, input_table='positions', value=mh_frac, mode='exact')
export_mod_table(db, 'adjusted_regions', 'region_results', format='parquet',
                 partition_by='chrom')
pack_mod_project(db, 'portable-study')
prune_mod_storage(db, previous=TRUE, caches=TRUE) # review plan first
```

Validation results and measured limits are recorded separately with this milestone's test, reference, recovery and package-check artifacts. No real-data throughput or scientific calibration result is implied by successful synthetic checks.

## Synthetic cohort measurement

A 200-vs-200 probe used 800,000 position-summary rows over 2,000 loci (two synthetic chromosome segments), with a 256 MB DuckDB limit and a 128 MB R buffer allowance. It completed without OOM:

| Stage | Elapsed seconds | Output |
|---|---:|---|
| 100-base windows, 25-base step | 28.789 | 32,000 sample-window rows |
| Direct two-group logistic | 2.397 | 2,000 loci |
| Native two-group beta-binomial | 3.924 | 2,000 loci |
| Exact all-locus QC | 1.785 | 400-sample correlation/PCA |

The operating system reported 444,301,312 bytes maximum resident set size for the full probe; a process-tree sample including the RSS probe itself reached 447,938,560 bytes. Other validation work ran on the machine during this measurement. These are synthetic cohort-shape measurements with warm caches, not whole-genome throughput estimates, raw CH3 import measurements or performance guarantees. See `six-cohort-benchmark.csv` and `benchmark-six-cohort.R`.
