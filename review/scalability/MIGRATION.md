# Scalability foundation: development migration notes

The subsequent [statistical optimization](NUMERICS.md) replaces logistic model fitting with a direct calculation and compiles beta-binomial batches. Source installation now needs Rcpp and a C++17 compiler. Beta-binomial output gains fit-status and convergence columns; failed fits have missing p-values, and constant loci have p=1 with undefined dispersion. Numerical differences from the old optimizer are possible. Use separate named outputs when comparing versions.

This branch is development version **2.0.0.9000**. It implements the execution foundation plus [external storage, reusable summaries, statistical recovery and bounded QC](STORAGE_RECOVERY_QC.md). It is not a production-qualified 100-vs-100 release.

## Preserve an existing analysis

Close the connection and copy the original database before trying the development branch. Reopen the copy and use new output names for corrected summaries. Existing tables are not automatically relabeled or recomputed.

Rebuild position summaries from raw calls. New positions represent anchored bases as `[start, start+1)`, including position zero. New windows use `[k*step, k*step+width)` on a zero-origin grid. Region membership includes the annotation start and excludes its end. Legacy positions may already have discarded start-zero calls; old counts cannot recover these observations. Raw CH3 coordinates are unchanged.

Do not combine legacy and corrected window results as if they used the same grid. Rerun downstream comparisons and classifications after changing their source summaries. Managed position/window/region/QC/statistical runs now track versions and stale dependencies; coverage of every public function remains planned.

## Bounded and restartable windows

```r
mod_db <- connect_mod_db("analysis-copy.mod.db",
                         memory_limit = "12GB", threads = 4,
                         temp_dir = "/path/on/disk/modseqr-scratch")
mod_db <- summarize_mod_positions(mod_db, output_table = "positions_v2")
mod_db <- summarize_mod_windows(mod_db,
                               input_table = "positions_v2",
                               output_table = "windows_v2",
                               window_size = 1000,
                               step_size = 10,
                               batch_size = 10000)
get_mod_window_status(mod_db, "windows_v2")
```

`batch_size` now means maximum output windows in a SQL batch. It was ignored in the integration implementation. Windows can consume raw calls or per-position counts, allowing reuse across window settings. Cached inputs must contain the selected independent/composite count columns.

After interruption, reconnect and repeat the same call. Completed window batches are skipped, including within a chromosome. Input contents and parameters must match. Changed inputs cause a clear error; a new output name or `resume=FALSE` starts a new run. Input verification adds a scan, but does not collect input data into R.

Recovery tables live persistently in the database, not in disposable scratch. Completed outputs become visible only after a successful transaction. If an existing window output is replaced, its previous data are retained under the `previous_table` name reported by `get_mod_window_status()`. Failed or abandoned runs retain their intermediate disk data. An automated recovery-data pruning interface is not yet provided.

Prefix aggregation/sorting still operates on one sample/chromosome in SQL and relies on engine spilling; `batch_size` does not bound that stage's input. Each window batch uses a bounded endpoint grid. No all-sample position-by-offset expansion occurs.

## Bounded statistical inputs

```r
mod_db <- calc_mod_diff(mod_db,
                       input_table = "windows_v2",
                       output_table = "comparison_v2",
                       cases = case_samples,
                       controls = control_samples,
                       calc_type = "beta_bin",
                       loci_per_batch = 1000,
                       n_cores = 2)
```

All selected observations at a locus stay together. Numerical batches are limited by `loci_per_batch`, with an additional nominal 250,000 sample-locus row cap based on distinct sample count. Inputs are expected to contain one row per sample/locus; duplication must not be used to represent additional biological replicates. A single locus's sample observations cannot be split. SQL methods write directly to the database. R methods collect a batch. Parallel workers spill to separate scratch directories, share the configured engine allowance with the parent, and return Parquet paths rather than entire result frames.

Chromosome input clustering and global BH adjustment still use disk-backed SQL stages. No change to test selection or per-locus statistical definitions is intended, apart from fixing the invalid logistic null design. Global BH is performed after combining all batches. Interrupted differential tests now resume committed locus batches. Parallel input and worker databases live beside the main database until success. Global correction has a separate recovery phase; previous successful output remains intact until replacement succeeds.

The engine allowance is not an aggregate process RSS cap. R, Arrow and worker runtime allocations require additional headroom. The default engine budget is approximately 50% of detected physical RAM and up to four threads. Scratch now defaults beside the database (`<database>.scratch`); explicitly select a disk-backed volume on systems with RAM-backed filesystems. Container-aware global resource accounting remains planned.

## Other behavior changes

- Raw import uses unique normalized paths; duplicate source paths are rejected, and matching basenames do not duplicate calls. Older files without `read_position` can import.
- New CH3 archives retain complete read identifiers by default. `short_ids=TRUE` remains an explicit legacy option. Already truncated identifiers cannot be reconstructed by this package.
- Read summaries group by both sample and read identity. The full region-only fragment-voting redesign is not yet implemented.
- The analysis wrapper honors named input/differential output tables and uses adjusted p-values for significant exports. Full per-sample CSV export is now opt-in with `export_all=TRUE`.
- Connection lifetime no longer relies on a registry that retains its owner environment. Explicit `disconnect_mod_db()` remains recommended when finished.
- Automatic cleanup no longer deletes user tables whose names start with `temp`, or issues VACUUM as a purported memory reset.

## Still to implement and validate

Project-folder packaging/migration, lineage across all legacy functions, resource limits across multiple open databases, finer prefix preparation checkpoints, adaptive boundary refinement with region-level inference, region-only fragment voting, paired/repeated-measures models, empirical-Bayes integration and whole-genome capacity qualification remain in the plan. See [storage and QC migration details](STORAGE_RECOVERY_QC.md) for the new defaults, missing-value policies, source relocation, reuse and recovery APIs.
