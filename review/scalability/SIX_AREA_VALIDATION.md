# Validation of the six-area scalability implementation

Date: 2026-09-11. Branch: `codex/scalability-foundation`.

- Full suite: **521 expectations across 89 tests**, zero failures, warnings or skips. Actual local PSOCK workers were enabled. Details: `six-test-summary.csv`.
- Source archive: `R CMD check --no-manual --ignore-vignettes` completed with **0 errors, 2 warnings and 3 notes**. The warning/note categories already existed: non-ASCII code strings, S3 print signature, dependency declarations, NSE/startup-code diagnostics, and an internal helper's documented argument. Details: `six-package-check.txt`.
- Two-group logistic and native beta-binomial: serial results equal resumed parallel results after interruption during parent ingestion. Details: `six-parallel-recovery.txt`.
- Covariate binomial, covariate beta-binomial and empirical Bayes: serial results equal resumed parallel results; empirical Bayes estimates one prior after worker results are combined. Details: `six-reference-validation.txt`.
- Empirical Bayes versus limma on 500 simulated loci: maximum absolute p-value difference **3.108624e-15**. Reference prior df 3.467287 and prior variance 0.6427948. The fixture has positive residual variances and equal residual degrees of freedom; it does not establish identical behavior for degenerate variances or newer unequal-df estimators.
- Fixed paired-subject GLMs and random-intercept models match their reference fits. Reference backend versions: glmmTMB 1.1.14, TMB 1.9.21; installed in temporary validation libraries, without replacing the user's default R library.
- Exact all-locus correlation/PCA matches in-memory correlation and PCA on a missing-data fixture, and resumes committed state without double-counting.
- Adaptive boundaries split an internal reversal; independent final summaries count each inside-region CpG once. Discovery/test sample overlap is rejected.
- Fragment tests verify inside-region membership, overlap deduplication and invariance to outside-region changes.
- Storage tests cover portable source relocation, incremental per-sample cache reuse, verified materialized-to-external conversion, conversion recovery, safe managed-cache pruning and detection of manually edited source views.
- Export tests cover resumed partitions, preserved prior results, unchanged first partitions during interrupted replacement, and removal of a partition from a replacement.
- Coverage-filter regression: a derived sample coverage column cannot become part of a genomic locus key. Filtering that retains every sample preserves both SQL and numerical test results.
- A synthetic **200-vs-200**, 2,000-locus probe completed windows, logistic tests, beta-binomial tests and exact QC with a 256 MB DuckDB limit and approximately 450 MB observed process memory. See `six-cohort-benchmark.csv`, `six-cohort-resource-profile.txt` and the implementation guide.

These checks verify implementation and numerical agreement on controlled fixtures. They do not qualify human whole-genome throughput, cold-disk I/O, realistic ONT skew/missingness, assay-specific null/power calibration, region-edge accuracy or cfDNA classification accuracy. Those remain part of the real-data work.
