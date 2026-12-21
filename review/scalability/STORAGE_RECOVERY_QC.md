# External storage, reusable summaries, statistical recovery and bounded QC

This milestone keeps DuckDB as the execution engine and CH3/Parquet as the source format. It adds external source registration, validated reuse of position/window/region summaries, restartable statistical batches, and bounded QC. Existing materialized databases remain usable. No existing database is automatically converted.

## Storage and provenance

`make_mod_db(..., storage="external")` is now the default. `calls` is a persistent view; raw calls are not copied into DuckDB. Each sample has a constant-labeled Parquet branch so filtering one sample can prune the other samples' files before scanning. The source manifest records normalized absolute paths, sample names, file sizes, modification times and MD5 checksums. Filters and the column projection are stored with it. Registration reads every file for its checksum and scans filtered calls for sample counts; it is not a metadata-only operation.

`storage="materialized"` retains the filtered-call copy option. `make_mod_db()` rejects a nonempty destination instead of clearing previous analyses. Reopen existing databases with `connect_mod_db()`.

The external `calls` view is read-only. Write transformed calls to a new output table, or use materialized storage for in-place SQL edits.

Treat registered source files as immutable. Managed raw-input operations check availability, size and modification time. `get_mod_sources(db, verify_checksum=TRUE)` performs an explicit content verification. A same-size modification with a restored timestamp is not detected by the cheap check. This is a provenance check, not protection against deliberate tampering.

Use `refresh_mod_sources(db, paths=...)` to relocate the same files, in manifest order. Checksums must match. To replace their contents, use `accept_changes=TRUE`; affected managed results are marked stale and retained. It never silently recomputes previous analyses. `rename_mod_samples(..., table_name="calls")` updates the external manifest and view and marks dependent managed results stale. Missing files can be inspected with `get_mod_sources()` without requiring that the view bind successfully.

The database, source CH3 files and recovery files collectively form an analysis. Moving only the database does not move its sources. A portable project exporter and an in-place materialized-to-external migration utility are not part of this milestone.

## Reuse and restart

Position, window and region summaries now default to `reuse=TRUE`. Reuse requires matching inputs and parameters and an unchanged completed output. Annotation content participates in region identity. Explicitly supplied position tables remain supported; windows and regions automatically share a persistent `cache_positions_*` table when given the same raw input, code definitions and filters. Overlapping windows are rejected as inputs to region aggregation.

Completed numerical summaries are fingerprinted in SQL without collecting their rows into R. External source identity comes from the manifest. These checks add reads: cache reuse is not free, but does not repeat raw call aggregation. Deterministic QC locus panels are also cataloged and reused.

Position and region jobs commit by sample/chromosome. Windows retain their within-chromosome output-batch checkpoints. Differential methods commit complete-locus batches and their completion markers in the same transaction. Restarting the same call after reconnect skips completed fits. Interrupted replacements take precedence over reuse of an older completed output. Changed inputs, filters, method, groups or batch size require a new output name or `resume=FALSE`. For summaries, set `reuse=FALSE` as well when deliberately forcing a fresh computation.

Parallel statistical execution keeps its exported input Parquet and one worker database per chromosome in `<database>.jobs/<run-id>/`. A worker can resume its own locus batches. Recovery paths follow the current database location: move its `.jobs` directory alongside it to retain worker checkpoints. A copied database uses a separate directory and cannot clean up the original analysis's worker files. Parent ingestion also commits rows and completion markers together, preventing duplicate results after interruption. These are durable intermediate summaries, even when the original CH3 calls are external. They are not placed in the operating system's temporary directory.

Global BH correction is a separate transactional phase after all batches. A run interrupted after correction can publish without refitting or readjusting. Public output names change only after success. Previous outputs remain under versioned `_modseqr_previous_*` names. Successful parallel publication removes the owned worker directory; failed and abandoned work remains available. There is no automatic pruning interface yet.

Inspect position/region/differential/QC state with `get_mod_run_status()` and window state with `get_mod_window_status()`. Status can be running, failed, complete, stale, superseded or abandoned. Dependencies are tracked for these managed producers, not arbitrary user SQL or every legacy read/classification/export function. Stale results remain readable. Rerun affected summaries and comparisons explicitly.

## QC behavior

Coverage and modification histograms now aggregate in SQL. They read the full table by default and return small statistics/histogram tables; quantiles are approximate. `get_mod_stats()` also aggregates per-CpG coverage thresholds in SQL instead of collecting every CpG. Case/control density plotting now uses a bounded 2-D histogram rather than collecting every point for kernel density estimation.

Correlation and PCA select complete locus identities, shared across all samples, with deterministic SQL hashing. The default maximum is 10,000 loci, reduced by `memory_mb` and sample count. SQL first aggregates duplicates, so at most one value per selected sample/locus enters R. `run_mod_qc()` constructs this panel once and shares it across correlation and PCA. It honors a named `input_table`, including raw calls via the position cache, and returns all QC components in `last_result`.

Missing observations remain NA, including windows. Correlation uses pairwise complete observations. PCA defaults to per-locus mean imputation, retaining loci observed in at least two samples; `missing="complete"` requests complete loci. The result reports the policy and number of imputations. PCA retains the previous sample-wise standardization across loci and defaults to ten leading score columns. Imputation changes the analysis and is not a substitute for examining missingness.

`max_rows` on correlation/PCA/the QC wrapper is now a legacy alias for the maximum number of shared loci, not independent sampled rows. Standalone distribution helpers still support row sampling when explicitly requested. A supplied panel is an explicit snapshot; construct a new panel after changing its source data.

The QC memory allowance is a conservative planning estimate for matrices and work buffers, not a process RSS limit. DuckDB's configured allowance, R runtime overhead and plotting allocations are additional. The panel reduces R transfer/matrix dimensions; SQL still scans source tables and performs locus selection under the engine limit.

## Example

```r
db <- make_mod_db(c(case1="/data/case1.ch3", control1="/data/control1.ch3"),
                  "analysis", storage="external", memory_limit="12GB", threads=4,
                  temp_dir="/disk/modseqr-scratch")
db <- summarize_mod_positions(db, output_table="cpg_counts")
db <- summarize_mod_windows(db, input_table="cpg_counts", output_table="windows_1kb",
                            window_size=1000, step_size=50)
db <- summarize_mod_regions(db, input_table="cpg_counts", output_table="genes",
                            region_file="genes.bed")
# Repeating these calls validates and reuses completed summaries.
db <- calc_mod_diff(db, input_table="windows_1kb", output_table="comparison",
                    cases="case1", controls="control1", calc_type="log_reg",
                    loci_per_batch=1000, resume=TRUE)
# After interruption: reconnect and repeat the same call with the same parameters.
get_mod_run_status(db)
get_mod_window_status(db)
db <- run_mod_qc(db, input_table="cpg_counts", value=mh_frac,
                 max_loci=10000, memory_mb=256, seed=1, plot=FALSE)
qc <- db$last_result
disconnect_mod_db(db)
```

The two-sample example demonstrates the API, not a replicate-aware statistical design. Use the existing beta-binomial model where its assumptions and biological replication fit the experiment.

## Validation and limits

The final regression suite passes **432 expectations across 67 tests**, with zero failures, warnings or skips, including actual parallel execution. Evidence is checked in beside this document:

- `storage-test-summary.csv`: regression tests, including external/materialized equality, relocation, changed/missing source detection, named-table staleness, summary reuse and tamper detection, partition restart, copied-database recovery isolation, transactional rollback, changed-input rejection, BH/publication restart, worker-batch restart, shared QC alignment, missingness, reference PCA/correlation, SQL coverage and bounded density grids.
- `storage-parallel-validation.txt`: real PSOCK interruption/reconnect checks for logistic and beta-binomial; resumed results match serial execution to tolerance 1e-12, without duplicate loci.
- `storage-package-check.txt`: `R CMD check --no-manual --ignore-vignettes` completed with zero errors, two existing warnings (non-ASCII strings and the print method signature), and three notes (dependencies, static analysis and older internal documentation). Vignettes and the PDF manual are outside this check.
- `storage-benchmark.csv` and `benchmark-storage-qc.R`: reproducible synthetic measurements on the reference Mac. The 800,000-call fixture produced an approximately 0.80 MB external database versus 4.47 MB materialized, excluding the shared source files. A sample-filtered query read one of four CH3 files (`storage-pruning-plan.txt`).
- The 200-sample QC fixture contains 5 million sample/locus rows. With a 32 MB R planning allowance, its panel contained 2,300 loci × 200 samples (460,000 values; approximately 3.69 MB matrix). The recorded run built that panel in 0.16 seconds, correlation in 0.08 seconds and PCA in 0.14 seconds. Full-table distribution aggregation took 0.21 seconds. These single-run timings on a non-isolated developer machine are illustrative, not promises for genomic data.

No whole-genome 100-vs-100 capacity claim follows from this benchmark. Sample/chromosome position aggregation and prefix preparation, chromosome statistical staging and global BH still rely on DuckDB spilling. An interrupted chromosome may need its input staging rebuilt. Resource coordination across multiple open databases, checkpoints within position/prefix preparation, all-function lineage, adaptive region boundaries, region-only fragment voting and new statistical designs remain separate work. Real-data qualification is pending the user's datasets.
