# Memory-aware execution and speed qualification — 2026-09-14

Latest follow-up: [external-drive tests, dense fragment cohorts, and statistical calibration](DENSE_COHORT_CALIBRATION.md). The calibration report identifies model and near-boundary numerical limitations.

Follow-up: [QC distribution caching, early pooled counts, and physical-file qualification](CACHE_POOLED_PHYSICAL.md).

Follow-up: [cohort capacity and failure recovery](STRESS_QUALIFICATION.md) covers synthetic 200/400-sample whole-genome logistic/QC runs, constrained-memory spill tests and the subsequent native QC/worker/recovery fixes. Its virtual cohorts do not establish independent-donor physical I/O throughput.

ModSeqR now sizes numerical and window batches from their working memory instead of fixed row limits. Fixed-width numerical inputs make this practical, but compressed database row size alone does not describe the live working set: temporary vectors, locus keys, sample matrices, and DuckDB operators also consume memory. Larger batches improve some functions; they do not always improve sorting or window aggregation.

## Implementation

- **Resources:** the default numerical allowance is half the configured non-engine allowance, capped at 1,024 MB. The total allowance is based on detected RAM and available cgroup/SLURM limits, or an explicit user setting. Preparation blocks default to 10 Mb instead of 100 kb. This is deterministic admission planning; it does not measure momentary system-free memory. Runtime process/worker RSS checks remain active.
- **Statistics:** `loci_per_batch=NULL` selects complete-locus batches from the method's working-set estimate. Beta-binomial planning uses the maximum actual rows per locus, including duplicate sample/locus rows. Long string keys are measured across the block, rather than inferred from a small sample alone. Explicit batch limits still apply.
- **Beta-binomial execution:** DuckDB orders observations and assigns locus IDs. R receives four numerical columns per observation and one copy of each locus key; it no longer sorts and groups a wide data frame or builds a flattened list of groups. The compiled likelihood and optimizer are unchanged.
- **Windows:** an exact maximum row count in 10 kb tiles bounds local position density. The planner combines that bound with window width, step, metric count, an operator workspace allowance, and one quarter of the actual DuckDB buffer limit. The configured genomic span still caps batches. Dense regions reduce batch size automatically; a SQL operation whose minimum estimated workspace exceeds the allowance may still require spilling.
- **Exact QC:** use direct chromosome/start ranges so DuckDB can prune blocks. When a block exceeds the R batch allowance, aggregate and order numerical sample/locus cells once on disk, then fetch by locus ID. Otherwise query the block once. The wrapper computes exact correlation/PCA state once, including when PCA uses complete cases. Duplicate cells and missing-value policies retain their previous meaning.
- **Position summaries:** committed rows and completion markers remain durable in the local database/WAL. DuckDB checkpoints when the WAL reaches a bounded size, instead of forcing a checkpoint after every genomic block. The WAL lives beside the database, preserving the persistent-local-storage design.

`get_mod_resources()$batch_plans` exposes the most recently calculated plan for each operation, including its allowance, dimensions, batch size and estimated working set. Statistical batch boundaries are stored in `_modseqr_batch_plans` before execution and reused on restart. Legacy runs retain the old batch-width scheme through repeated interruptions.

### Numerical working-set model

For a numerical batch, the planner uses:

```
loci = floor((R allowance - fixed state) /
             (maximum rows per locus * bytes per row + bytes per locus))
```

The result is capped at one million loci and any explicit user limit; the preparation block can contain fewer loci. A batch cannot split a locus across samples. Insufficient memory for even one complete locus is rejected before collecting its numerical data.

| Operation | Working-set allowance |
|---|---|
| Beta-binomial | 96 bytes per observation, plus at least 256 bytes per locus and a key-copy allowance |
| Logistic test | SQL aggregates samples first; R reserves 768 bytes per locus plus key copies |
| Exact QC | 128 bytes per sample/locus cell, 64 bytes per locus, plus 160 × sample_count² bytes for sample matrices |
| Generic R methods | Six estimated input copies, exact maximum string lengths in the block, and per-locus workspace; conservative existing limits remain |

These are conservative allocation models, not exact process RSS predictions or OS-enforced limits. DuckDB has a separate engine/spill budget. R/package startup memory, allocator retention, and external model libraries also matter. Fixed-schema numerical data permits substantially more reliable sizing than arbitrary R callback outputs.

## Measured comparison

The benchmark uses the same 18 independent donors and filtered GRCh38 data as the completed full analysis: chromosome 22 for raw-call position construction, and chromosomes 1 and 22 for windows, both tests, and exact QC. It recomputes 10,047,485 sample-position rows, 18,640,907 sample-window rows, and 1,039,414 eligible loci per statistical method. QC uses 1,048,365 PCA loci and imputes 236,461 values.

The reference installation is `a5eabae`, used for the completed full analysis. Both versions use a 12 GB total allowance, 4 GB DuckDB buffer limit, two DuckDB threads, 256 MB numerical allowance and one statistical worker on the Apple M3 / 24 GiB machine (R 4.6.1, DuckDB R package 1.5.4.3). The first comparison holds preparation blocks at 10 Mb; a separate tuning pass uses 40 Mb. Original data and the full scientific analysis are read-only inputs to separate benchmark databases.

| Stage | Reference, 10 Mb (s) | Optimized, 10 Mb (s) | Optimized, 40 Mb (s) | Speedup with 40 Mb |
|---|---:|---:|---:|---:|
| Positions (chr22) | 46.6 | 40.1 | 33.0 | 1.41× |
| Windows (chr1 + chr22) | 143.5 | 94.0 | 95.1 | 1.51× |
| Logistic (chr1 + chr22) | 64.8 | 50.4 | 27.2 | 2.38× |
| Beta-binomial (chr1 + chr22) | 173.7 | 144.8 | 127.1 | 1.37× |
| Exact QC (chr1 + chr22) | 38.2 | 12.5 | 12.0 | 3.19× |

Peak sampled RSS (GiB), including the R process and DuckDB:

| Stage | Reference, 10 Mb | Optimized, 10 Mb | Optimized, 40 Mb |
|---|---:|---:|---:|
| Positions (chr22) | 1.412 | 2.595 | 1.555 |
| Windows (chr1 + chr22) | 1.467 | 3.009 | 1.510 |
| Logistic (chr1 + chr22) | 1.413 | 1.418 | 1.752 |
| Beta-binomial (chr1 + chr22) | 1.428 | 1.523 | 2.031 |
| Exact QC (chr1 + chr22) | 3.370 | 2.318 | 2.220 |

RSS was sampled approximately every two seconds and may miss short peaks. Every benchmark completed without an OOM. Using more of the available memory can improve throughput; observed RSS also depends on buffer residency and allocator retention.

These are observed single runs, not repeated statistical estimates. OS cache state and ordinary machine load can affect the differences. A few short unit-test/documentation tasks ran during the first optimized pass; the larger-block tuning pass runs separately. The 10 Mb reference already used the earlier recommended block setting, so this comparison does not inflate improvements by comparing against the former 100 kb default.

## Validation and restart safety

- Full suite: 96 tests and 580 expectations passed, without failures, errors, warnings or remaining skips. The local-socket parallel test was rerun with worker sockets enabled and passed.
- Tests cover memory planning for 18, 200 and 400 samples; duplicate cells; long region names; dense spatial tiles; too-small allowances; persisted and legacy statistical boundaries across repeated interruptions; exact QC batching and both missing-value policies; and a single exact-state computation in the QC wrapper.
- All benchmark position/window rows agree exactly, with unique keys and matching counts. Both optimized beta-binomial outputs agree exactly; the maximum logistic difference is 7.78e-16.
- QC across both optimized settings: maximum correlation difference 2.83e-12. Maximum relative PCA variance/score-Gram differences are below 2.4e-11. Larger batches change floating-point summation order. Score-Gram comparison avoids eigenvector sign ambiguity.
- A separate process was forcibly terminated with SIGKILL after committing its first position batch, while 99,098 bytes remained in an uncheckpointed WAL. Reopening and resuming produced all 10,000 unique positions and exactly conserved calls. No source data or prior analysis was used for this crash test.

## Full-genome QC follow-up

Recomputed exact QC over all **204,657,463 sample-window rows**, spanning 734 genomic blocks. It finished in **238.084 seconds (3.97 minutes)**, versus **672.439 seconds (11.21 minutes)** in the completed September 12 analysis: an observed **2.82× speedup**. Peak sampled RSS was **3.709 GiB**, compared with 4.064 GiB previously. This follow-up used the 10 Mb setting and a fresh benchmark database attached to the original analysis read-only. The reference was measured on a different day, so this is not a controlled repeated timing estimate.

All 11,756,234 input loci, 11,676,449 PCA loci, and 5,598,404 imputed values match the saved full analysis. Maximum correlation difference is 5.35e-13; relative PCA variance/score-Gram differences are below 9e-12. The original full-genome statistics, summaries, exports and scientific report were not changed.

## Settings and compatibility

For new work, automatic resource and numerical batch defaults are sufficient:

```r
configure_mod_resources()
# Open the database and run the usual summary, differential and QC functions.
get_mod_resources()$batch_plans
```

For an explicit allowance matching this benchmark:

```r
configure_mod_resources(total_memory = "12GB", r_mb = 256,
                        block_bp = 10000000, spill_limit = "20GB")
# connect_mod_db(..., memory_limit = "4GB", threads = 2)
# calc_mod_diff(..., loci_per_batch = NULL)
# run_mod_qc(..., mode = "exact", memory_mb = NULL)
```

A new run can use `block_bp=40000000` for the larger-block setting. Manual `batch_size`, `loci_per_batch`, `r_mb` and QC `memory_mb` limits remain available. The 10 Mb default is retained because increasing block size did not improve window throughput in this benchmark and can increase peak memory. There is no universal speed-optimal batch size determined by RAM alone.

When resuming a run created before these default changes, restore its original effective resource and batch settings. Statistical runs previously defaulted to 1,000 loci; windows resolved their default to `min(10000, max(1, floor(old_block_bp / step_size)))`. Use that explicit window batch size and the original R allowance/block span. The package rejects mismatched run parameters instead of guessing boundaries. Alternatively use a new output name or explicitly start a replacement run. Completed summaries and the existing full scientific analysis remain intact.

The aggregate timing/memory measurements are in `memory-speed-benchmark.csv`. Donor-level benchmarks, logs, validation evidence, saved batch plans and runnable local scripts remain in the Git-ignored `review/scalability/local-old-young/speed-2026-09-14/` directory. No donor-level data is committed or uploaded. Real 200–400-donor throughput and low-memory spill performance remain unqualified by this 18-donor benchmark.
