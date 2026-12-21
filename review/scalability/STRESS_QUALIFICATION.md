# Cohort capacity and failure recovery — 2026-09-14

Latest follow-up: [external-drive tests, dense fragment cohorts, and statistical calibration](DENSE_COHORT_CALIBRATION.md). The calibration report identifies model and near-boundary numerical limitations.

Follow-up: [QC distribution caching, early pooled counts, and physical-file qualification](CACHE_POOLED_PHYSICAL.md).

## Scope

These engineering tests expand the coverage and missingness patterns of the 18
GRCh38 donors into 200- and 400-sample synthetic cohorts (100 vs 100 and 200 vs
200). They exercise the complete sample dimension. Replicated samples are not
independent donors: their p-values are not scientific results, and the tests do
not establish calibration or power.

Input positions/windows are virtual views over the original analysis, attached
read-only. Thus the tests measure logical cohort processing, intermediate
storage, and memory. They do not measure reading hundreds of separately stored
CH3 genomes. The chromosome-22 window test does materialize its entire output.
The original CH3 files and the completed 18-donor analysis were not modified.

Hardware: Apple M3 MacBook Air, 24 GiB RAM, eight CPU cores, local SSD. R 4.6.1;
DuckDB R package 1.5.4.3. Ordinary runs use a 12 GB total allowance, 4 GB database
buffer limit, two database threads, 256 MB numerical allowance, 10 Mb preparation
blocks and one statistical worker. Native QC benchmarks set
`VECLIB_MAXIMUM_THREADS=1`; the package does not change the user's global BLAS or
thread settings. Worker tests use four workers and a shared engine allowance.

Measurements are single runs, with approximately two-second RSS/spill sampling
unless stated otherwise. Short peaks can be missed. Some package checks and
small stress tests ran concurrently. The 200-sample whole-genome run also
overlaps the 400-sample QC run. Timings are capacity observations rather than
controlled speed estimates or a direct sample-count scaling comparison. Aggregate results are in `stress-benchmark.csv`.

## Completed chromosome and adversarial tests

| Workload | Time | Peak RSS | Result |
|---|---:|---:|---|
| 400-sample chr22 windows | 371.0 s | 1.216 GiB | 57,251,175 materialized sample-window rows |
| 400-sample chr22 logistic | 18.9 s | 2.104 GiB | 146,089 eligible loci |
| 400-sample chr22 beta-binomial | 206.7 s | 2.354 GiB | 146,089 eligible loci |
| 400-sample chr22 exact QC, R matrix path | 109.0 s | 1.899 GiB | 150,269 input/PCA loci |
| Same QC, native matrix path | 15.9 s | 1.841 GiB | Same dimensions and missingness |
| Dense generated windows, 400 samples | 68.9 s | 0.548 GiB | Four million materialized windows, 256 MB database limit |
| 400-sample beta-binomial, four workers | 21.3 s | 2.081 GiB | 15,742 loci across four 1 Mb chromosome slices |
| Same beta-binomial, one worker | 44.0 s | 0.845 GiB | Every result field agrees exactly |

The observed QC improvement is 6.84-fold on this machine's reference R BLAS.
The final macOS header selection was also rerun under concurrent load (21.9 s)
and produced the same native QC results. This benefit depends on the BLAS used
by R; an R installation already using an optimized BLAS may improve much less.

The dense fixture has CpGs every two bases, deterministic missing positions, a
sparse gap, varying coverage, 20 kb windows and 10 bp steps. It verifies all four
million output keys are unique and checks 25 selected windows against independent
direct range sums. Counts reach 9,663,092,701 per window, beyond 32-bit integers.
RSS for this fixture is the process maximum reported by the operating system.
The runnable fixture is `benchmark-dense-windows.R`.

Every chr22 sample-window count/fraction agrees with the corresponding original
parent summary. Statistical eligibility, sample counts, group totals, mean
fractions and unique keys agree with an independent multiplicity-weighted
18-parent reference. Global BH correction agrees with R's `p.adjust()`.
Two hundred logistic loci were also checked with independent R binomial GLMs;
maximum p-value difference was 2.35e-11. The four-worker result agrees exactly
with serial execution, including dispersion, likelihood-ratio statistics,
convergence flags, raw p-values and globally adjusted p-values.

Chr22 beta-binomial fit flags were retained: 117,291 `ok`, 124 `constant`, 27,846
`boundary`, 827 `nonconverged`, and one `non_nested`. Flagged fits require the
usual inspection; increasing synthetic cohort size does not remove fitting
failures. Failed fits retain missing p-values. These frequencies reflect cloned
inputs and should not be interpreted as assay-level expectations.

QC retains all 150,269 loci and reports 2,856,425 imputed cells. Relative PCA
variance/score-Gram differences versus the R matrix path are below 1.1e-13;
maximum correlation difference is 6.30e-14. Score-Gram comparison avoids
eigenvector sign ambiguity.

Batch allowance probes on the same 400-sample chr22 QC input selected 749 loci
at 64 MB, 4,494 at 256 MB, and 19,475 at 1,024 MB. The 64 MB probe took 23.2 s
at 1.586 GiB peak RSS; the 1,024 MB probe took 19.7 s at 2.520 GiB. Both retained
all loci/missingness counts and agreed with reference PCA within 3e-12 relative
precision. These concurrent-load probes support the planner's memory tradeoff;
they do not identify a universal speed-optimal batch size. Automatic defaults
remain unchanged.

## Hard crash, spill exhaustion and recovery

A separate 400-sample chr22 logistic run was forcibly killed after a numerical
batch and its completion marker had committed. Retrying with a 512 MB database
limit and an 8 MB scratch quota caused the intended DuckDB spill-quota error.
The prior published output and all pre-kill completion markers remained intact.

Increasing only the scratch quota to 8 GB allowed recovery to finish in 25.1 s.
Observed spill reached 693.9 MiB; peak RSS was 0.805 GiB. All 146,089 results
matched the earlier successful run (p-values and BH exactly; fractions within
9e-15). No statistical preparation tables remained after successful recovery.

A separate test ran both exact QC and beta-binomial fitting with a 512 MB
engine allowance, 64 MB numerical allowance, one database thread and an 8 GB
scratch quota. QC completed in 47.8 s (0.787 GiB peak sampled RSS, 62.2 MiB
observed spill). Beta-binomial completed in 374.9 s (0.862 GiB RSS, 775.1 MiB
spill). Every beta-binomial result field, including convergence/status flags and
missing p-values, agrees exactly with the higher-memory run. QC agrees within
1.1e-12 relative PCA precision. Histogram counts and independently weighted
means were also checked. These tests ran alongside the whole-genome jobs.

This exhausts DuckDB's configured spill quota, not the physical filesystem.
Physical ENOSPC during output/manifest writes and power loss across every
publication phase remain separate failure-injection work. No shared disk was
filled or unrelated process terminated.

## Fixes prompted by the stress tests

1. **QC matrix work:** native symmetric/general cross-products preserve the
   existing exact moment formulas. macOS uses Apple Accelerate; other platforms
   use R's linked BLAS. `MODSEQR_USE_R_BLAS=1` at source installation selects the
   R path on macOS. `get_mod_resources()$matrix_backend` reports the selection.
   Older macOS deployment targets retain the compatible legacy interface.
2. **Worker memory accounting:** PSOCK workers can be reparented outside the
   initiating process tree. Explicit registered worker PIDs are now included in
   RSS checks and removed from the registration set when the cluster exits.
   The original four-worker observation was 3.47 GB aggregate versus 0.75 GB
   when counting only descendants. This fixes a material guard undercount.
3. **Crash-owned intermediates:** statistical preparation names are now stable
   for a checkpoint. A successor replaces that run's tables and cleans them on
   successful exit. The old behavior left a 9,549,240-row preparation table after
   the crash/retry test. Already orphaned tables from older versions are not
   automatically deleted.
4. **Resume preparation:** durable completed-block markers avoid rebuilding
   finished blocks when resuming within a chromosome. Numerical batches and
   their persisted boundaries remain the restart units. An interruption after
   the last numerical batch but before the block marker may rebuild that one
   block, while retaining its committed numerical results.

## Whole-genome results

The 400-sample logistic run processed 4,547,572,565 logical sample-window rows
and retained 11,633,770 of 11,756,234 loci under the configured group-coverage
filter. It completed in 1,612.479 seconds (26.87 minutes), with 3.577 GiB peak
sampled RSS and no observed spill at the 4 GB engine allowance.

The 200-sample logistic run processed 2,273,950,227 logical sample-window rows
and retained the same 11,633,770 eligible loci. It completed in 1,092.311 seconds
(18.21 minutes), with 2.132 GiB peak sampled RSS and no observed spill.

The 400-sample exact-QC wrapper completed in 1,885.254 seconds (31.42 minutes),
with 3.513 GiB peak sampled RSS and no observed spill. It retains all 11,756,234
loci and reports 154,921,035 imputed cells. Counts, histograms, logistic outputs,
global BH, correlations and the independent weighted PCA reference all pass.

The 200-sample exact-QC wrapper completed in 969.327 seconds (16.16 minutes).
It retains all 11,756,234 loci and reports 77,296,573 imputed cells. Its full output
validation also passes.

| Synthetic comparison | Logical sample-window rows | Logistic | Exact-QC wrapper |
|---|---:|---:|---:|
| 100 vs 100 | 2,273,950,227 | 18.21 min | 16.16 min |
| 200 vs 200 | 4,547,572,565 | 26.87 min | 31.42 min |

All four runs stayed below 3.6 GiB sampled process RSS at the 4 GB engine
allowance, without observed spill. Their original source is the same immutable
18-donor summary; physical I/O from 200–400 independently stored genomes is not
represented. The 200- and 400-sample runs overlapped as described above.

Across both genomes, statistical counts/fractions agree with the weighted
reference within 7e-15; global BH agrees within 3e-16. Correlations agree with the
original parent correlations within 2e-13. Histogram counts match exactly and
pooled modification means agree within 8e-8 percentage points (floating-point summation order
changes across billions of rows). Quantiles remain explicitly approximate.

The independent PCA reference reads only 18 parent columns per genomic block,
fills missing values using cohort multiplicities, and accumulates moments with
R's reference matrix operations. It then expands the resulting sample Gram
matrix to 200/400 samples for PCA. This avoids allocating a genome-by-400 matrix.
Both cohorts agree within 2.6e-12 relative PCA variance/score-Gram precision.
Detailed aggregate checks are in `stress-genome-validation.csv`.

The remaining prominent speed targets are reusable QC distribution summaries
and earlier group-count aggregation for pooled statistical tests. Distribution
summaries still scan every logical row before exact matrix processing; the
current statistical scheduler still prepares sample rows before pooled tests
reduce them. These optimizations are not implemented by this qualification.

## Validation and limits

The regression suite passed 604 expectations in 100 tests with no failures,
warnings or skips. Tests cover live worker PID registration, reparented-worker
accounting, completed-block recovery and matrix equivalence. The R BLAS fallback
build passes the native matrix tests. The final source-package check (`--no-manual --ignore-vignettes`) has zero errors,
two pre-existing warnings (non-ASCII R strings and the print-method signature),
and three pre-existing notes (imports, static code checks and documentation).
Current and older macOS matrix interfaces compile; Linux and Windows were not available for runtime validation.

Full dense whole-genome beta-binomial fitting and full materialization of
400-sample genome-wide window outputs have not been qualified here. The latter
is estimated to exceed the available disk budget on this machine: chr22's
window table occupies approximately 2.23 GB of database blocks, implying about
177 GB for 4.55 billion rows if that compression ratio holds, before other
outputs, intermediate work or scratch. Approximately 109 GiB was free at the
start. This is a storage extrapolation, not a measured full-genome output size.
Actual independent 200–400
donor datasets, physical input I/O, filesystem exhaustion during final writes,
and assay-level statistical calibration remain to be tested. The tests above
do not establish an OS-enforced memory ceiling: planning and RSS guards act
between bounded operations, and database/BLAS allocators can retain memory.

Detailed local inputs, donor mappings, scripts, logs, checkpoint databases and
saved QC results remain under the Git-ignored
`review/scalability/local-old-young/stress-2026-09-14/` directory. Only aggregate
engineering evidence and data-free fixtures are committed.
