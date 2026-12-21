# Six-area implementation work log

User authorization: implement remaining areas 1–6; real-data qualification is separate.
Branch: codex/scalability-foundation. Starting commit: c42ec1b.

Acceptance checklist (do not describe as complete until implemented and tested):
- [x] Resource controller: shared engine allowances, runtime/batch budgets, effective container/scheduler memory, scratch quota/status; bounded genomic position/window/statistical preparation; narrow global BH.
- [x] Legacy execution: restartable read summaries, filtering/trimming, classification and exports; projected/bounded/lazy/iterator collection; comprehensive producer dependencies and named-table consistency.
- [x] Adaptive regions: coarse discovery, fine boundaries, independent final inference, unique inside-region counts, metadata and validation.
- [x] Fragment voting: raw inside-region CpGs only, overlap deduplication, inspectable evidence, one sample/read label, unknown/conflict policy.
- [x] Storage management: portable project pack/open, existing DB conversion, incremental samples/import, safe pruning, layout options/probes.
- [x] Statistical/QC modes: explicit metadata/design/contrast; covariates, pairing/repeated subjects; empirical-Bayes execution; exact all-locus correlation/PCA with bounded R state.
- [x] Numerical reference comparisons, failure/recovery regression tests, synthetic cohort measurement, documentation, source-package checks and commit.

Implemented with explicit independent discovery/test samples and one metadata row per sample_name, with optional subject IDs/covariates. No implicit biological-sample splitting. See SIX_AREA_IMPLEMENTATION.md for interfaces, migration and tested limits.

Real-data cohort qualification remains separate and is not represented as completed by this milestone.

Final verification: 521 expectations / 89 tests, no failures, warnings or skips. Source-package check: 0 errors, 2 pre-existing warnings, 3 pre-existing notes. Scientific calibration on real assays remains part of real-data qualification.
