# Full-genome 18-donor qualification — 2026-09-12

The full GRCh38 old-versus-young workflow completed on the user's Apple M3 computer with 24 GiB RAM. The pipeline, from source registration through verified exports, took **151.4 minutes (2 hours 31 minutes)**. Peak sampled R-process RSS was **4.544 GiB**, with **no OOM and no observed scratch spill**. These measurements supersede the earlier chromosome-only runtime extrapolation for this cohort. They do not establish hundreds-versus-hundreds performance.

## Scope and resources

- 18 independent donors: 10 old cases and 8 young controls; all retained.
- External CH3 input: 40,169,489,914 bytes and 7,148,135,977 original rows. No raw-data copy into DuckDB and no source modification.
- CpG-only calls (`query_kmer=CG`), read length >=50, probability >=0.9, base quality >=10; no flag exclusion.
- 5,619,773,798 filtered calls across 444 contigs and 6,912 sample/contig combinations.
- 493,426,561 sample-position rows; 204,657,463 sample-window rows.
- 1,000-base windows, 250-base steps, zero-origin half-open coordinates. Combined m+h; at least two covered donors in each group for testing. No covariates supplied.
- 10 Mb execution blocks, two DuckDB threads, 4 GB DuckDB buffer limit, 12 GB shared session allowance, 256 MB planned R buffers, one numerical worker, and 40 GB scratch quota.
- Analysis installation pinned to `a5eabae`. The later source-view validation fix `abc64a8` was tested and committed separately without changing the active installation.

## Measured stages

| Stage | Seconds | Minutes | Peak sampled RSS (GiB) |
|---|---:|---:|---:|
| setup | 136.818 | 2.28 | 3.576 |
| inventory | 169.428 | 2.82 | 4.005 |
| positions | 4051.114 | 67.52 | 4.544 |
| windows | 1717.185 | 28.62 | 4.101 |
| log_reg | 478.269 | 7.97 | 2.562 |
| beta_bin | 1654.341 | 27.57 | 2.938 |
| qc | 672.439 | 11.21 | 4.064 |
| reports | 6.964 | 0.12 | 3.319 |
| exports | 25.113 | 0.42 | 1.637 |
| verify | 54.230 | 0.90 | 4.109 |

Stages used separate R processes. RSS was sampled approximately every two seconds and can miss brief peaks. The pipeline elapsed time includes setup and a short runner restart after a completed stage; stage durations are complete individual executions. Visual review and the additional small fit-reference check occurred afterward and are excluded. Original files and reusable summaries were not recomputed during that review.

The final database is 20.52 GB (19.11 GiB), plus 1.60 GB of exports. Original 40.17 GB CH3 files remain separate. About 109.6 GiB of disk space remained at the end. Resource limits are admission/configuration limits, not an OS-enforced RSS cap. Since this run did not spill, it does not qualify spill performance under tighter limits.

## Correctness and analytical outcome

- Exact source/position call conservation for all 6,912 sample/contig combinations.
- Direct count agreement for 14,370 sampled sample-windows, spanning all represented contigs.
- Both statistical tables contain exactly the 11,538,284 eligible coordinates, checked independently against sample-window coverage. Thirty-eight input contigs have no eligible test windows; 406 contigs are exported per method.
- P-values and adjusted p-values pass range/missingness checks. Independent R genome-wide BH correction agrees with both methods to maximum absolute error 2.22e-16.
- Exported Parquet row counts match the database; all managed runs and the window run completed.
- Twelve nonoverlapping strong raw-p-value beta-binomial windows agree with an independent R profile-likelihood calculation: maximum LRT difference below 2.7e-9, maximum p-value difference below 2.7e-16. The profile calculation explicitly includes dispersion boundaries after an initial finite-difference reference optimizer encountered convergence trouble. No analysis result was changed.
- Exact QC used 11,676,449 PCA loci and imputed 5,598,404 sample-window values. All five generated figures were visually reviewed.

The beta-binomial model has **zero genome-wide discoveries at FDR 0.05** (minimum adjusted p=0.17738). It retains 80,397 failed fits with missing p-values: 80,378 nonconverged and 19 non-nested, or 0.697% of eligible windows. Dispersion-boundary fits (2,554,377) and constant windows (6,847) are labeled separately.

The pooled logistic model reports 694,486 significant windows, including 70,494 with absolute reported effects >=10 percentage points. Those logistic-only signals are not supported by the model accounting for donor variability. Overlapping windows are not independent regions, and this unadjusted analysis neither establishes nor excludes age effects.

## Scalability implications and artifacts

Position construction remains the longest stage, followed by window construction and beta-binomial fitting. Exact QC took 11.2 minutes, substantially longer than a simple extrapolation of the warm chromosome benchmark; its repeated block queries merit profiling before larger cohorts. The present run demonstrates bounded memory on 18 full genomes, not a performance guarantee for 200 or 400 donors.

The full run also exposed DuckDB regrouping an external UNION ALL view after reopening, which could trigger unnecessary full-call fingerprints. Commit `abc64a8` preserves manifest identity across this harmless rewrite and retains verified compatibility with existing content-signature checkpoints. Its regression suite passed 448 expectations across 55 tests, with no failures or warnings. This optimization was not used to improve the reported active-run timings.

Aggregate measurements are in [real-full-genome-benchmark.csv](real-full-genome-benchmark.csv). The Git-ignored `local-old-young/full-genome/` directory retains the final scientific report, immutable-source manifest, donor mapping, database, both full result exports, fit flags, QC, all verification evidence, session details, and restartable scripts. Donor-level artifacts are not committed or uploaded.
