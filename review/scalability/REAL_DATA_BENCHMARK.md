# Real-data chromosome-22 qualification — 2026-09-12

**Subsequent full-genome validation is complete:** the 18-donor pipeline took 151.4 minutes with peak sampled RSS 4.544 GiB. See [FULL_GENOME_BENCHMARK.md](FULL_GENOME_BENCHMARK.md) for measured results, which supersede the extrapolations below.

The 18-donor pipeline completed on the user's Apple M3 computer with 24 GiB RAM. Changing genomic execution blocks from 100 kb to 10 Mb reduced the sum of position, coarse-window, logistic, beta-binomial and exact-QC timings from **1,584.305 seconds (26.4 minutes) to 84.910 seconds**, an **18.7-fold improvement**. Biological window definitions and counts were unchanged. This is a chromosome-scale qualification, not a demonstrated whole-genome or 200-vs-200 runtime.

## Input and settings

- GRCh38; 10 old and 8 young independent donors, confirmed by the user. Explicit sample mapping was checked against all 18 files.
- Original CH3 files total 40,169,489,914 bytes (37.41 GiB) and 7,148,135,977 rows. Files remain external and were not modified or copied into DuckDB.
- Chromosome 22 contains 101,283,989 calls after default filters: read length >=50, call probability >=0.9, base quality >=10; no flag filter.
- The filtered data span positions 10,510,234 through 50,808,245 inclusive and produce 10,047,635 sample-position rows.
- There are 220 non-CG records in the filtered input (all unmodified). These were retained for the benchmark's default-package behavior and recorded for review before a final CpG-only analysis.
- Shared session allowance 12 GB; DuckDB buffer limit 4 GB; two DuckDB threads; one statistical worker; 256 MB R buffer allowance; 40 GB scratch quota. These are admission limits, not an OS-enforced RSS cap.
- Both window runs use width 1,000 bases. The coarse grid steps 250 bases; the default grid steps 10 bases. Statistical tests and exact QC use the coarse grid and combined m+h counts. Old donors are cases; young donors are controls. Tests require at least two covered samples in each group; other coverage filters were not tuned.
- Tests use the package installation from commit `80c03f0`. A subsequent working-code fix changes statistical progress messages and reported chromosome totals only.

## Measurements

All times are elapsed seconds for complete stage executions. Stages run serially; the larger-block passes follow the baseline and benefit from warm filesystem caches. Cache warmth and database layout can affect comparisons, but every position pass still computes from the external CH3 calls and has its own named output.

| Operation | 100 kb execution blocks | 10 Mb execution blocks | Speedup |
|---|---:|---:|---:|
| Positions from CH3 | 1,277.238 | 41.862 | 30.5x |
| Windows: width 1,000 / step 250 | 84.654 | 18.204 | 4.7x |
| Logistic: 144,377 windows | 91.376 | 4.744 | 19.3x |
| Beta-binomial: 144,377 windows | 111.028 | 18.720 | 5.9x |
| Exact correlation and PCA | 20.009 | 1.380 | 14.5x |
| **Sum of those stages** | **1,584.305** | **84.910** | **18.7x** |

Additional measurements:

- Source registration, including checksumming all original files: 70.498 seconds. Chromosome call inventory: 8.837 seconds. These are excluded from the stage sums.
- Intermediate 1 Mb position blocks: 176.438 seconds, 7.2x faster than 100 kb. Full position outputs matched exactly.
- Position-summary reuse with validation: 7.273 seconds. Coarse-window reuse with validation: 0.174 seconds. These are excluded from compute-stage sums.
- Default 10-base-step windows: 148.352 seconds and **64,405,804 sample-window rows**.
- Coarse 250-base-step windows: **2,576,209 sample-window rows**.
- The windows-per-batch ceiling remains 10,000. Therefore 10 Mb configuration still limits the default 10-base-step windows to 100 kb batches; their 148-second measurement should not be divided by the coarse-window speedup.

The strongest finding is execution granularity: many tiny persistent jobs were expensive on these real files. Larger units preserve within-chromosome recovery but increase the amount of work repeated after interruption. These timings do not isolate how much of the speedup comes from scan repetition, planning, transaction/checkpoint overhead or warm caches. No new database engine or statistical language was necessary for this improvement.

## Memory and storage

Peak once-per-second observed R process RSS across the measured runs was **1.919 GiB**. No scratch spill was observed and no pipeline stage ran out of memory. Stages share an R process within each pass, so retained buffers can contribute to a subsequent stage's peak; these are not isolated per-function memory requirements. The sampling interval can miss brief peaks.

Baseline database allocation grew by approximately:

- 208 MB for positions and source metadata combined;
- another 106 MB for coarse windows;
- another 1,132 MB for default fine-step windows.

The retained local project is about 2 GB after keeping baseline and tuned tables for comparison. Allocation deltas include implementation/recovery overhead and are not portable compression guarantees. Original 37.41 GiB CH3 files are separate.

## Correctness and QC

- For all 18 samples, summed position call counts equal the filtered raw-call inventory.
- Every row of both larger-block position outputs matches the 100 kb output, checked sample by sample with bidirectional `EXCEPT ALL`.
- Every tuned coarse-window row matches the baseline coarse-window output exactly.
- Direct position sums match 216 checked coarse sample-windows and 195 checked fine sample-windows, selected through deterministic hashed window starts.
- Both statistical outputs contain 144,377 loci. Every field agrees across block settings at relative/absolute tolerance 1e-8; **p-values agree exactly**, including the missing-value pattern.
- Thirty-two nondegenerate real-data logistic results agree with standard R binomial GLMs within 1e-8. The exact observed errors are retained locally in `logistic-glm-reference.csv`.
- Exact QC uses 147,176 loci and imputes 76,052 missing sample-window values with locus means. Correlations differ by at most 9.35e-14 across block sizes. PCA variances and retained score Gram matrices agree at tolerance 1e-8.
- The theoretically zero final PCA component was reported as standard deviation zero in one pass and 4.91e-6 in another (variance about 2.41e-11). Comparing square roots near zero caused an initial overstrict validation failure; variance and retained-component comparisons confirm roundoff rather than a changed PCA result. The nonzero component standard deviations differ by at most 1.95e-11.
- Observed-position coverage varies approximately 4.72–18.55 calls per position between donors. No donors were excluded. Local PCA and coverage figures are exploratory QC, not evidence of an age-associated effect.

Beta-binomial diagnostics require follow-up before final scientific interpretation:

| Fit status | Windows |
|---|---:|
| OK | 117,399 |
| Boundary | 26,194 |
| Constant | 38 |
| Nonconverged, p-value left missing | **746 (0.52%)** |

The nonconverged fits carry optimizer code 52 in the null model, alternative model, or both. They are preserved and marked rather than assigned successful p-values. The same windows fail under both execution settings. This benchmark does not establish inferential calibration, remove the need for coverage/QC choices, or provide genome-wide multiple-testing correction from a chromosome-only run.

## Settings for the next run

On these data and this computer, the tested 10 Mb configuration is a useful starting point:

```r
configure_mod_resources(total_memory = '12GB', r_mb = 256,
                        block_bp = 10000000, spill_limit = '40GB')
db <- connect_mod_db('study.mod.db', memory_limit = '4GB', threads = 2)
db <- summarize_mod_positions(db, output_table = 'positions')
db <- summarize_mod_windows(db, input_table = 'positions',
                            output_table = 'windows_1000_250',
                            window_size = 1000, step_size = 250)
```

Use an explicitly named position table so downstream comparisons reuse it. Increasing execution blocks does not increase biological window width or change CpG membership. Reconfigure before starting a run; changing block parameters cannot resume an unfinished run that used different parameters. Existing matching completed summaries remain available. The package-wide defaults have not been changed on the strength of a single cohort.

A simple 3-billion-base / 40.30-million-base extrapolation gives **about 1.8 hours for the tuned five-stage coarse workflow on these 18 donors**, excluding registration and extra validation. The measured default fine-window stage alone extrapolates to **about 3.1 hours**. These are planning calculations, not validated full-genome forecasts: chromosome-specific density, gaps, larger database size, cold I/O, repeated source validation, spills and sustained hardware behavior can change scaling. Hundreds of samples have not yet been tested with real data.

The same crude allocation extrapolation suggests roughly 20–25 GB for positions plus coarse windows, and around 100 GB for positions plus fine windows, before additional results, versions and recovery/scratch space. Check actual free capacity before expanding the run; about 137 GiB was free at the start of this chromosome benchmark.

## Reproduction and status

Aggregate timings are in [real-chr22-benchmark.csv](real-chr22-benchmark.csv). The local `local-old-young/` directory contains sample mapping, original logs, resource samples, restartable runner scripts, database, equivalence checks, fit diagnostics, PCA and coverage plots. That directory is Git-ignored, and no donor-level artifact is committed or uploaded.

Two runner issues were corrected without recomputing completed stages: initial connection setup and trailing runner text. A third initial validation failure concerned the near-zero PCA component described above. Every reported compute timing comes from a complete individual stage; these are not sums of partial attempts. The final tuned runner completed successfully.

The statistical progress fix was checked with the existing compiled-statistics and scalability-foundation suites: **255 expectations across 17 tests passed**, with no failures or warnings. A full package check was not repeated for this message-only change. All benchmark processes are stopped and the database is closed after validation.
