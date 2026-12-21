# QC distribution caching, pooled counts and physical CH3 files

This follow-up implements the first two remaining speed improvements and tests separately written synthetic files. The previous 200/400-sample benchmarks joined repeated copies of 18 donors; those tests did not exercise hundreds of distinct CH3 files. Neither fixture establishes scientific performance in independent donors.

## Distribution reuse

`plot_mod_cov()` and `plot_mod_modfrac()` now persist small summaries, approximate quantiles and exact histogram bins in the existing recovery/result catalog. Cache identity includes the named input, measured column, scaling, bin configuration and input signature. Reopening a database preserves the cache. Results are published atomically, retained versions use the existing lifecycle machinery, and a changed/corrupt cached result is rebuilt.

The default `cache=TRUE` validates the measured column with an order-independent fingerprint scan. It avoids recalculating quantiles and the histogram, while detecting edits made directly through SQL. Unrelated column changes do not invalidate a univariate distribution. `cache=FALSE` recomputes without using or creating a cache. A `max_rows` sample is always drawn anew and is never cached.

An explicit `cache_version="my-immutable-input-v1"` avoids the input scan. This is a caller-managed immutable input identifier: change it whenever the input values change. The version does not independently detect changed input. Content validation remains the safe default. The QC wrapper accepts `distribution_cache` and `cache_version`; correlation/PCA retain their separate validation.

```r
# Validated distribution reuse, including after reopening the database.
plot_mod_cov(db, input_table = "windows", plot = FALSE)
plot_mod_modfrac(db, input_table = "windows", value = "mh_frac", plot = FALSE)

# Only when the caller controls and versions an immutable input.
run_mod_qc(db, input_table = "windows", value = mh_frac, plot = FALSE,
           distribution_cache = TRUE, cache_version = "cohort-windows-v1")
```

## Early pooled counts

Simple `log_reg`, `fast_fisher`, `r_fisher` and `prop_z` reduce each filtered genomic block to one row per locus before disk staging and sorting. Logistic invalid-count checks, unweighted sample-fraction reporting, Fisher distinct sample counts and pooled fractions, and proportion-test reporting retain their previous definitions. The reductions occur after sample/site/group coverage filtering. Beta-binomial, covariate/subject models and sample-based tests keep their required sample-level data.

Fisher and proportion-test loci that will be rejected later retain their place in checkpoint numbering. Persisted batch plans continue unchanged on restart. New parallel pooled runs transfer sufficient counts instead of sample rows; a persisted transfer-format marker preserves the sample-row format of older incomplete exports.

The physical fixture exposed an additional cost before fitting: DuckDB pushed the case/control `CASE/IN` expression into a scan, repeatedly comparing each row with hundreds of strings. A one-second process profile confirmed this in string-equality loops. That attempt was stopped after 205.56 seconds, before the first statistical checkpoint was created. Group assignment now joins a small literal lookup relation, with case precedence, duplicate input rows and excluded samples preserved. This change also applies to non-pooled tests using the same group preparation.

### 400-sample chromosome comparison

Apple M3 MacBook Air, 24 GiB RAM; R 4.6.1 and DuckDB R 1.5.4.3. Two DuckDB threads, 2 GB engine allowance, 256 MB R planning allowance, 10 Mb genomic blocks. This comparison still uses the repeated-parent chr22 view, isolating the code change against the prior implementation (`2133bde`). It contains 57,251,175 logical sample-window rows and 146,089 eligible result loci. Single observed runs; synthetic file generation and some tests overlapped, so these are not controlled hardware scaling estimates.

| Operation | Previous (s) | Updated (s) |
|---|---:|---:|
| Logistic | 25.864 | 6.093 |
| Fast Fisher | 39.697 | 11.128 |
| Pooled proportion | 22.959 | 7.150 |

An independent join of all old/new outputs verified matching schemas, keys, row counts, missing-value patterns and all numeric columns, including global BH values. Counts matched exactly. Maximum numeric differences were 9.33e-15 (logistic), zero (Fisher) and 1.02e-14 (proportion).

| Distribution | Recompute (s) | First validated cache build (s) | Validated reuse (s) | Explicit-version reuse (s) |
|---|---:|---:|---:|---:|
| Coverage | 2.533 | 3.074 | 0.373 | 0.031 |
| Modification percentage | 2.962 | 3.421 | 0.486 | 0.025 |

Cache-build time includes the initial validation scan. Explicit-version first builds took 2.648 and 3.211 seconds. Reused bins and summaries matched the freshly computed results; quantiles remain approximate. Timings and numerical checks are in `cache-pooled-benchmark.csv` and `cache-pooled-validation.csv`.

## Physical-file fixture

The user authorized synthesizing a cohort because a large independent-donor cohort is not available. The generator writes 400 separate Parquet/CH3 files with sample-specific call codes, coverage/missingness, read identifiers and quality fields. These are newly encoded files, not links or views over 18 repeated files. Each file spans chr1–22/X, using the [UCSC hg38 chromosome lengths](https://hgdownload.soe.ucsc.edu/goldenPath/hg38/bigZips/hg38.chrom.sizes).

This is deliberately sparse: approximately one million candidate positions per sample, regularly spaced across the chromosome spans, with 2–4 calls at covered positions and approximately 1/23 positions missing per sample. It has no reference sequence, realistic fragment structure or calibrated biological variation. It is an engineering fixture, not a realistic whole-genome ONT cohort.

Generation produced 1,147,788,033 call rows in 5,443,768,400 bytes across 400 files, taking 352.053 seconds of measured per-file generation time. Registration with `storage="external"`, including checksums, took 17.088 seconds. No raw calls were copied into the analysis database.

The newly mounted BigData SSD reported 454 GiB free, but directory enumeration and creation stalled in macOS filesystem calls. The stalled benchmark commands were stopped. The physical-file run therefore uses the internal SSD. Its compressed source files fit in RAM, OS caches were not flushed, and these timings must not be described as cold external-drive bandwidth or validation of full-coverage hundreds-of-donor storage capacity.

### Source planning discovered by the fixture

DuckDB pruned unrelated UNION branches before reading files, but still bound the 400 source branches for every small position-summary query. The package now resolves validated canonical external inputs to per-sample SQL queries once and uses the relevant query for each block. Custom `calls` views and other named inputs use their original relations, so user filters are preserved.

A representative query aggregating 31,599 positions from one sample/chr1 block took 0.532/0.489/0.493 seconds through a 400-file UNION view, versus 0.006 seconds in each direct-file repetition. All counts matched exactly. This measures query setup plus execution, not an 80-fold improvement of the complete analysis. See `source-planning-benchmark.csv`.

The first position run was deliberately interrupted to install this fix; the corrected run resumed its committed partitions and finished the position summary in 545.818 seconds of resumed execution. This is not a fresh-from-zero timing and excludes the interrupted attempt.

The window stage exposed a separate pre-existing bug: a batch size of 100,000 was rendered as `1e+05`, changing SQL integer division to floating-point arithmetic and making the `range()` endpoints invalid. Batch sizes now use the existing integer-literal formatter. A new regression covers automatic and explicit 100,000-window batches across the 100 Mb boundary, checking starts, ends and counts. The failed window preparation left the completed positions intact.

### Reusable sample layouts discovered by the fixture

The first physical window pass was CPU-bound on repeated source filters. `pragma_storage_info('positions')` showed `Min: syntheti, Max: syntheti` for the sample-name column: the eight-byte string bounds could not distinguish the synthetic sample names. This is relevant to real cohorts with long common naming prefixes, too. The earlier repeated-parent view benchmark did not expose this physical-table behavior.

For window inputs with at least 32 samples and one million rows, the package now prepares a narrow, sample-partitioned Parquet layout beside the database. Its identity depends on the selected source contents, columns and filters, and is reusable across window widths/steps. It keeps the original input unchanged. Raw CH3 files remain external; the default window path partitions count summaries, not complete CH3 records. Raw `use_cache=FALSE` inputs partition only sample/chromosome/start/call-code columns.

Writer fan-out is estimated from engine memory, thread count, row width and row-group buffers, capped at 32 samples per ownership chunk and eight open output files. Smaller-memory retries subdivide the writers without changing completed chunk ownership. Per-chunk manifests validate sizes and mtimes, recover completed work, and rebuild missing/damaged chunks. This does not provide cryptographic validation of every cached file on each reuse. Layouts travel with packed projects; active/failed window runs protect them from pruning. QC distribution caches now participate in explicit cache pruning as well.

Window rows and batch completion markers remain committed together in the local database WAL. The explicit checkpoint after every sample/chromosome has been removed, matching position summaries' threshold-based checkpointing. The partitioned layout uses extra disk space and has a first-build cost; the intended benefit is predictable selective reads and reuse in later window analyses.

The slow physical window pass was stopped and resumed after these changes. The corrected window execution took 1,025.980 seconds (17.10 minutes), including layout preparation, resume validation and final publication. This is a resumed execution, not a fresh end-to-end timing. Its process peaked at 3,821,371,392 resident bytes (3.56 GiB); macOS reported a separate peak physical footprint of 4,556,033,888 bytes.

### Reproduction and regression checks

`benchmark-physical-cohort.R` accepts an output directory, sample count, candidate sites per sample, and an optional stage. Use `generate`, `import`, `positions`, `windows`, `qc`, `logistic`, `validate`, or `all`. The default is 400 samples and one million candidate sites per sample. Existing generation markers and database checkpoints allow resumption. The QC stage measures coverage/modification distributions; it does not run correlation or PCA. `validate-physical-statistics.R DIRECTORY [400]` independently checks selected logistic results against R GLMs and all global BH values against `p.adjust()`.

The physical pipeline uses two engine threads, a 4 GB engine limit, a 256 MB R batch-planning allowance, an 8 GB total-memory guard, 100 Mb genomic blocks and a 16 GB spill allowance. These are budgets rather than guarantees that OS process memory equals the engine limit. Windows are 1 kb wide with a 1 kb step, so this sparse fixture has no overlapping-window amplification. The calls remain external; persisted positions, windows and narrow reusable layouts consume additional disk.

The final built-package regression run passed 113 tests / 695 expectations with no failures, warnings or skips. Coverage includes interrupted/resumed publication, legacy statistical preparation, named inputs, layout damage/rebuild, lower-memory layout recovery, relocation, cache invalidation and numerical parity. The built package check finished with no errors and the same two existing warnings and three notes (non-ASCII code, S3 signature, imports/static analysis and Rd usage). The checked package includes the atomic transfer-marker publication and group-lookup changes. See `cache-pooled-test-summary.csv` and `cache-pooled-package-check.txt`.


### Completed physical results

All 400 newly encoded source files have distinct verified checksums. The 1,147,788,033 raw calls produce 382,601,278 position rows and 382,601,278 sample-window rows. Per-sample raw call totals match both summaries exactly. Position counts also equal the sum of window site counts. A direct raw-call join verifies total, methylated and hydroxymethylated counts for 138 selected windows across three samples and all 23 chromosome spans.

| Operation | Measured seconds |
|---|---:|
| Generate 400 files (sum of per-file measurements) | 352.053 |
| Register external files and checksums | 17.088 |
| Positions, corrected resumed execution | 545.818 |
| Windows, corrected resumed execution | 1,025.980 |
| Coverage distribution: build / validated reuse | 10.729 / 1.439 |
| Modification distribution: build / validated reuse | 13.408 / 1.723 |
| Pooled logistic, after group-lookup fix | 46.399 |
| Source checksums and count validation | 45.480 |

Do not add these into a fresh end-to-end estimate: positions/windows reused committed work from interrupted attempts. The logistic timing is a completed fresh calculation after the earlier attempt was stopped before creating statistical checkpoints. The group-lookup fix is additional to the early-pooled comparison shown above. Other regression checks overlapped some measurements.

Logistic produced 999,991 unique loci with finite p-values in [0,1]. All global BH values match R's `p.adjust()` within 1.12e-16. For 69 loci (three per chromosome), independent sample-level R GLMs match p-values within 3.10e-15, sample-fraction differences within 2.78e-16, and case/control sample counts exactly. These validate numerical execution on this fixture, not biological calibration or the appropriateness of pooling for independent-donor inference.

| Measured process | Maximum resident memory (GiB) |
|---|---:|
| Corrected resumed positions process | 3.99 |
| Corrected resumed windows process | 3.56 |
| Both QC distributions and cache reuse | 2.32 |
| Source/count validation process | 4.78 |

The positions process also attempted window preparation before encountering the integer-literal error. macOS denied the final logistic process's resource-counter query, after R had completed successfully; its elapsed timing is valid but no peak-memory figure is claimed for that stage. The separate source/count and GLM/BH validators both completed successfully afterward. Resident-memory measurements differ from macOS physical-footprint accounting; both raw values are retained where available in `physical-cohort-memory.csv`.

The analysis database occupied 14,918,365,184 bytes at validation, and reusable window layout files occupied 1,334,059,270 bytes, in addition to the 5,443,768,400 external source bytes. Original CH3 files remain external and unmodified. Results are recorded in `physical-cohort-timings.csv`, `physical-cohort-validation.csv`, and `physical-statistical-validation.csv`.

This completes the requested distribution reuse, early pooled aggregation and distinct-file synthetic engineering exercise. Qualification on the external drive and a realistic dense, fragment-bearing cohort remains unmeasured. The fixture establishes correctness and bounded observed memory for this workload; it does not establish full-coverage 200-vs-200 ONT performance.

Follow-up correction: the standalone generator and independent statistical validator originally passed their configuration to `dbConnect()` instead of the DuckDB driver constructor. Those two helpers did not enforce their requested limits in DuckDB R 1.5.4.3. Their scripts are corrected in the [dense-cohort follow-up](DENSE_COHORT_CALIBRATION.md). Package-managed connections used by import, positions, windows, QC and logistic were configured correctly; their observed timings and memory figures above remain measurements of those runs.
