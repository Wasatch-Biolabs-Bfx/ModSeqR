# Scalability foundation implementation

Follow-up: [direct logistic and compiled beta-binomial implementation](NUMERICS.md) records the subsequent numerical optimization, benchmarks and validation. The subsequent [storage, recovery and QC milestone](STORAGE_RECOVERY_QC.md) adds external sources, validated summary reuse, statistical checkpoints and bounded QC. The measurements below describe the earlier foundation milestone.

Prepared 11 September 2026 on branch `codex/scalability-foundation`, based on the fetched integration commit `02ae2637c983798cc0e5fe58c46d05290082b343`. That integration includes main commit `c87c41018c2e4bf0c8e1c2928baa6372c927616f`. The [review and plan](PLAN.md) records the original findings and the maintainer's decisions. This milestone implements the first execution changes; it does not complete the entire plan.

## Delivered

- **Restartable windows:** cumulative per-position counts and endpoint lookups replace the position-by-offset expansion. Work is isolated by sample/chromosome, window output batches are bounded, empty genomic gaps are skipped, and completed batches survive reconnects. Previous completed outputs remain available while replacement runs execute and after successful replacement.
- **Bounded differential execution:** all eight methods use complete-locus batches. SQL methods write directly to SQL tables; R methods collect one batch. Parallel workers use private scratch directories and a divided engine memory allowance, returning Parquet paths. Global BH adjustment still follows combination of all results.
- **Resource defaults and connection ownership:** approximately half of detected RAM and at most four threads by default; scratch beside the database; safe fallback for unavailable core information; connection finalization no longer defeated by a registry retaining its owner.
- **Correctness and usability fixes:** full-path import identity, support for CH3 inputs without read positions, full read identifiers by default, sample-qualified read groups, valid logistic null design, named analysis outputs, opt-in full CSV export, and preservation of user tables during cleanup.
- **Coordinate migration:** positions and intervals now consistently use anchored, zero-based, half-open membership in the changed summary paths. Development version is `2.0.0.9000`; see [migration instructions](MIGRATION.md) before rerunning an existing analysis.

## Validation

Environment: Apple M3 MacBook Air with 24 GB RAM and 8 CPU cores; R 4.6.1, DuckDB R 1.5.4.3, Arrow 24.0.0. Benchmarks explicitly limit DuckDB to 256 MB and two threads. That engine limit is not a process RSS measurement.

The local test suite reports **160 passed expectations, zero failures, one skipped parallel test** across 47 test cases. The skip is due to blocked localhost sockets in the sandbox. Results are in [foundation-test-summary.csv](foundation-test-summary.csv); [test-summary.csv](test-summary.csv) is the separate, original integration baseline.

New regression tests compare windows with a brute-force reference across arbitrary width/step combinations, position zero, sample/chromosome boundaries, a billion-base sparse gap, and different batch sizes. They verify transaction rollback, restart after a committed batch, changed-input rejection, old-output retention, and equivalence between raw and position-count inputs. Statistical tests compare small and large locus batches for all eight methods, verify complete-locus inputs, and compare the logistic likelihood-ratio calculation with R's reference model. Further tests exercise connection garbage collection, import identity, older CH3 schemas, and named outputs.

The separate [real-worker validation](validate-parallel.R) passes for `fast_fisher`, `r_fisher`, `log_reg`, and `beta_bin`: serial and two-worker results agree within `1e-12`, including adjusted p-values and output schema. The fixture includes factor-valued identifiers and a chromosome containing only cases. It also checks restoration of the parent connection's memory allowance. Worker initialization was corrected to load the requested installation before deserializing package functions.

The final source-package check (`R CMD check --no-manual --ignore-vignettes`) completed with **zero errors, two warnings and three notes**. Installation, loading, examples, manual statistical validation, and package tests passed; the installed-package test suite reports **166 passed expectations, zero failures and no skips**, with real parallel workers enabled. The warnings concern existing non-ASCII source strings and the `print.mod_db` method signature. Notes concern dependency declarations, static analysis of R code, and older internal-helper documentation. These are recorded in [foundation-package-check.txt](foundation-package-check.txt); this is not a warning-free release check. Vignettes and the PDF manual were not validated. Three examples requiring user-provided databases now correctly show explicit connections and are marked non-executable without those inputs.

## Capacity probes

Both implementations use the same synthetic data: 20 samples, one chromosome, calls every 10 bases, and 1,000-base windows at a 10-base step. The old function is sourced from the integration snapshot while sharing the installed foundation helpers. This isolates the window algorithm rather than benchmarking two fully separate package installations. The old function runs first, so cache/order effects are uncontrolled. Timings are single runs, not statistical performance estimates.

| Input calls | Old logical offset rows | Integration | Foundation |
|---|---:|---:|---:|
| 500,000 | 50 million | 1.551 s, completed | 1.890 s, completed |
| 5 million | 500 million | OOM after 36.087 s | 12.158 s, completed |

The smaller run shows restart/transaction setup overhead and provides **no speedup claim**. Its full integer counts agree after translating the legacy grid on this deliberately aligned fixture. For the larger run, no old/new output comparison is possible because the old run fails. This demonstrates improved capacity for this workload under a tight engine budget; it does **not** establish human whole-genome 100-vs-100 capacity.

Raw results: [small probe](foundation-benchmark.csv), [large probe](foundation-benchmark-large.csv). To reproduce using an installed branch build, run `benchmark-windows.R` with three arguments: the integration version of `R/summarize_mod_windows.R`, either `25000` or `250000` positions per sample, and an output CSV path. Set `R_LIBS` if the development installation is outside the default libraries. Original review prototype timings in `probe-results.txt` describe a different, simplified algorithm and must not be attributed to this implementation.

## Remaining limits

Prefix preparation is still one sample/chromosome SQL aggregation and sort; it relies on spilling and can fail when engine operators exceed the available budget. Differential input clustering and global BH adjustment also remain large SQL stages. The numerical row allowance assumes one row per sample/locus; duplicate inputs are not a supported representation of replication. R, Arrow, and worker runtime overhead sit outside the engine allowance.

Statistical batch recovery, managed-result staleness and bounded QC have since been implemented; see the follow-up linked above. Lineage across all legacy functions, recovery-data pruning, a project-folder migration utility, adaptive region boundaries and region-level inference, region-only fragment voting, paired/repeated/covariate models, empirical-Bayes integration and whole-genome capacity qualification remain later milestones. See the implementation sequence and acceptance gates in [PLAN.md](PLAN.md).
