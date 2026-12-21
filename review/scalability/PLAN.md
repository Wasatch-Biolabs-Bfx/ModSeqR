# ModSeqR scalability review and implementation plan

Prepared 11 September 2026. Target: the user's Apple M3 MacBook Air, 24 GB unified RAM, 8 CPU cores (4 performance + 4 efficiency), with ample scratch storage as requested. Priority failures: `summarize_mod_windows()` and differential tests. This is a code review, diagnostic experiment, and implementation plan; it does not claim that a 100-vs-100 whole-genome run has been demonstrated.

## Recommendation

**Keep DuckDB and CH3/Parquet. Change the algorithms, physical data layout, and unit of work before considering a different database.** Use R for the public interface, SQL for scanning and additive aggregation, and a small compiled numerical component where per-locus optimization or rolling calculations warrant it.

The central problem is that “database-backed” currently does not imply a bounded working set. Some paths collect entire columns or chromosomes into R; others perform enormous SQL expansions or repeated scans. Chromosome-sized jobs grow with cohort size. DuckDB spilling cannot rescue R allocations or eliminate the arithmetic and I/O required by hundreds of billions of intermediate rows.

The implementation order should be:

1. Remove hidden full-data collection and correct invalid import/window/statistical behavior.
2. Introduce a shared memory budget and resumable jobs bounded by rows/bytes, with genomic boundaries handled explicitly.
3. Replace sliding-window expansion with rolling/prefix aggregation over reusable per-sample position counts.
4. Run differential tests on complete, bounded locus blocks; preserve the statistical method and perform global multiple-testing correction.
5. Implement region-only fragment scoring and make QC, plotting, exports, and convenience wrappers follow the same resource contract.
6. Establish measured capacity limits for 100-vs-100 and 200-vs-200 workloads on this machine class.

## Requirements established in the maintainer interview

These requirements refine the initial review and take precedence over its provisional implementation choices.

| Area | Agreed requirement |
|---|---|
| Persistent intermediate files | They support recovery and avoid relying on server temporary directories that may reside in RAM. Preserve durable, explicitly disk-backed intermediate storage; temporary-table spill capability alone does not meet this requirement. |
| Restart granularity | Recover completed samples/chromosomes at minimum. Resumption within a chromosome is desirable. Current recovery behavior has not been established. |
| Reuse and named tables | Users rerun different windows, annotations, sample groups and statistical methods. Named inputs/outputs are a core workflow and must work consistently across functions and wrappers. |
| Organisms | Support human and model organisms. Do not assume human chromosome names, lengths, chromosome counts or balanced chromosome sizes. |
| Statistical designs | Independent groups, paired observations, repeated measurements and covariate adjustment are desired capabilities. Their release stages and model implementations must be explicit. |
| Runtime experience | Reliable completion matters more than a fixed time target. Long operations need progress bars and useful status; hours or days can be acceptable for large studies. |
| Discovered regions | A region is a stretch of consistent CpG behavior. Known annotations remain the responsibility of `summarize_mod_regions()`. Do not use CpG density to define regions initially. |
| Window defaults and refinement | The 1 kb/10 bp defaults were inherited from a collaborator, not fixed scientific requirements. Larger steps are acceptable if subsequent refinement produces accurate boundaries and trustworthy region-level significance. |
| Fragment classification | Only CpGs inside a region contribute evidence. Outside CpGs are generally uninformative. Produce one combined fragment label using voting-style evidence across informative regions; contradictory or insufficient evidence may yield `unknown`. |
| Result lineage | Preserve named results when inputs change and mark affected results as based on older inputs. Do not automatically delete or rebuild them. |
| Packaging and migration | A portable project folder with a database, manifests and associated CH3/Parquet files is acceptable. A major release with explicit migration is acceptable. |

No numerical classification thresholds, default new window sizes, or region-significance procedure were selected in the interview. These remain implementation/calibration decisions to evaluate with representative data and existing classifier examples.

## Repository state and review scope

Fetched GitHub before reviewing the implementation. The working branch was fast-forwarded from `429c4d1` to `d596409`; existing untracked files were preserved. No production R functions were edited. The other branches were exported into isolated temporary directories for comparison, rather than merged into the user's checkout.

| GitHub branch | Reviewed commit | Package version | Significance |
|---|---|---|---|
| `main` | [`c87c410`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/tree/c87c41018c2e4bf0c8e1c2928baa6372c927616f) | 1.1.3 | Current default branch; July 23 coverage-filter changes; older connection and statistical architecture |
| `feature/persistent-connections` | [`d596409`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/tree/d596409143d2294585deee1b66d8ccd61652c571) | 1.3.1 | Current local branch after update; persistent connections, SQL tests and chromosome workers |
| `merge/main-into-persistent-connections` | [`02ae263`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/tree/02ae2637c983798cc0e5fe58c46d05290082b343) | 1.3.1 | August 18 integration branch; primary baseline for line references and local diagnostics |
| `wip/eb-beta-bin-on-merge` | [`1657552`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/tree/16575523b70526e2c2b2951af3344cdb6d04880e) | 1.3.2 | Experimental empirical-Bayes dispersion and covariate-aware beta-binomial work |

Reviewed README, NEWS, the walkthrough, package metadata/documentation, R implementations and available tests. In particular, the installation instructions on `main` do **not** install the newer integration code. Select and test a single release baseline before publishing performance claims or recommendations.

## What is failing, and why

Findings below refer to the integration commit unless explicitly marked otherwise. “Confirmed” means demonstrated locally on synthetic data; “code evidence” means an identifiable mechanism whose production magnitude still needs profiling.

### 1. Sliding windows multiply work by 100 at the defaults

[`summarize_mod_windows.R:158–217`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/summarize_mod_windows.R#L158) creates 100 offsets for `window_size=1000`, `step_size=10`. It aggregates positions for **all selected samples on a chromosome**, then cross joins those rows to the offsets before regrouping. The cross product need not be resident all at once, but it still creates 100 times as many logical input rows for the aggregation, and a large number of output groups.

Current `main` uses a different tradeoff: repeated offset scans, with sample/chromosome loops and broader staging. The integration branch reduces repeat scans but increases the simultaneous cohort working set. Neither is an adequate scaling boundary. `batch_size` is ignored by the newer window implementation.

**Confirmed:** 100,000 synthetic sample-position rows expanded logically to 10,000,000 rows. An aligned rolling calculation gave identical compared counts without that expansion. Three local runs took 0.175–0.206 seconds for the cross join and 0.039–0.059 seconds for rolling aggregation. This is a small, dense, aligned fixture and demonstrates the mechanism; it is not a general speedup claim or a complete replacement implementation.

### 2. Every differential method has an unexpected R-memory entry point

[`calc_mod_diff.R:365–366`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/calc_mod_diff.R#L365) uses `unique(dplyr::pull(in_dat, sample_name))`. This transfers a string reference for every selected sample-locus row before deduplicating in R. It affects even the ostensibly all-SQL tests, including the EB branch.

**Confirmed:** 1,000,000 repeated names from 200 samples produced an approximately 8 MB R vector; performing `distinct(sample_name)` in SQL transferred 200 names, approximately 13 KB. At a billion rows the character-vector references alone are roughly 8 GB, before other allocations.

Fix this immediately with SQL `DISTINCT`, then use a small sample manifest so validation does not require rescanning the analysis table at all.

### 3. Chromosome streaming is not a cohort-independent memory bound

[`calc_diff_betabin.R:234–284`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/calc_diff_betabin.R#L234) and [`calc_mod_diff.R:997`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/calc_mod_diff.R#L997) collect all sample observations on a chromosome for beta-binomial and logistic fitting. Grouping and model fitting add allocations. The newer Wilcoxon path computes ranks in SQL but collects chromosome-wide results into R before appending them. Fisher collects chromosome-wide aggregated counts.

[`calc_mod_diff.R:661–756`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/calc_mod_diff.R#L661) adds further risks: a full filtered Parquet export, independent DuckDB worker instances without explicit resource budgets, and `parLapply()` returning a list of **all chromosome results** before the parent writes them. Thus parallel execution accumulates genome-wide results in the parent despite the streaming comments.

The EB branch starts budgeting workers, but [`calc_diff_eb.R:206–214`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/16575523b70526e2c2b2951af3344cdb6d04880e/R/calc_diff_eb.R#L206) parses only GB-like strings, substitutes 24 GB when parsing fails or the user's setting is NULL, and enforces a 2 GB floor per worker. It does not account for the parent or collected R frames. It retains chromosome collection and result-list accumulation. This should be replaced by the common scheduler, not extended independently.

### 4. DuckDB configuration and documentation give false assurances

[`connect_mod_db.R:175–187`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/connect_mod_db.R#L175) defaults to 75% of detected RAM and all but one logical core. [`modhelper_positions.R:6–35`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/modhelper_positions.R#L6) detects physical RAM rather than an effective shared process/container budget and does not handle an NA core count. Multiple databases and workers can independently claim these budgets.

DuckDB explicitly documents that some operations allocate outside its buffer manager; `memory_limit` is not a process-RSS limit. For OOM troubleshooting it recommends reducing threads and, in relevant circumstances, limiting DuckDB to 50–60% of total RAM. R, Arrow, workers and the OS require separate headroom. [DuckDB OOM guidance](https://duckdb.org/docs/current/guides/performance/oom).

The NEWS claim that only persistent tables can spill is incorrect for current DuckDB: configured temporary tables can spill too. **Confirmed locally:** a 2-million-row temporary table under a 64 MB engine limit created about 29 MB of spill files. The maintainer clarified two additional reasons for persistent intermediates: recovery and avoiding RAM-backed temporary filesystems on servers. Retain that durable storage design, while correcting the spill explanation. [Temporary table documentation](https://duckdb.org/docs/current/sql/statements/create_table).

`CHECKPOINT` synchronizes the WAL with the database file; it is not a general guarantee of released R or process memory. `VACUUM` does not reclaim space. Remove these as unconditional “memory cleanup” explanations and choose checkpoint timing for durability and measured storage behavior. [CHECKPOINT](https://duckdb.org/docs/current/sql/statements/checkpoint), [VACUUM](https://duckdb.org/docs/current/sql/statements/vacuum).

### 5. Import and storage layout amplify later work

[`make_mod_archive.R:40–68`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/make_mod_archive.R#L40) uses a lazy Arrow dataset and compressed Parquet, a useful foundation. However, it sets no explicit genomic clustering, partitioning, or row-group policy. Input ordering may be favorable for some files, but the package does not guarantee that chromosome/position filters prune most row groups.

`make_mod_db()` copies all selected raw calls into DuckDB. Positions, regions and windows then independently reaggregate those calls, with additional `DISTINCT`, counts, staging writes and scans. Sample/chromosome loops over an unclustered table can repeatedly touch unrelated data. Query-plan and row-group evidence is needed to quantify this for real files.

[`make_mod_db.R:290–326`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/make_mod_db.R#L290) maps filenames using an OR between full path and basename. Besides obstructing a simple equality join, this can duplicate observations when two files share a basename. **Confirmed:** two one-row CH3 files in different directories produced four imported rows, two in each sample. Use a validated, unique full-path/file-ID mapping; reject conflicting sample assignments.

### 6. QC can undo the benefits of database-backed analysis

[`calc_mod_samplecor.R:104–185`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/calc_mod_samplecor.R#L104) and [`plot_mod_pca.R:73–124`](https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/02ae2637c983798cc0e5fe58c46d05290082b343/R/plot_mod_pca.R#L73) collect full tables by default and pivot them into wide matrices. A single dense double matrix is 8 × loci × samples bytes, before reshaping, scaling, transposition, and PCA loadings. At 28 million loci and 200 samples, that is 44.8 GB for one matrix.

Sampling arbitrary sample-locus rows is also unsuitable for cohort PCA: it removes common loci across samples. A fixture with 200 samples and 100 loci retained zero complete loci after sampling 1,000 rows, but retained five when sampling five locus IDs and fetching all their samples. Window correlation additionally replaces missing observations with zero; preserve missingness instead of equating no coverage with no modification. The PCA code scales sample columns across features before transposition, despite describing feature scaling; explicitly define and test the intended normalization before replacing it.

`plot_mod_cov()` and `plot_mod_modfrac()` pull entire numeric columns by default. `get_mod_stats()` collects its complete position-count table. `plot_mod_diff_density()` collects all points and passes them to `MASS::kde2d`; a small displayed grid does not bound the input or the intermediate kernel matrices.

### 7. Correctness problems must be fixed before optimizing equivalent results

These are directly relevant to scaling because larger studies make duplicated, omitted, or misassigned observations more damaging:

| Issue | Evidence and required decision |
|---|---|
| Coordinate inconsistency | Archive documentation specifies 0-based half-open coordinates. Summaries filter `start > 0`; positions emit `end=start`; windows emit `start+width-1`; region joins use inclusive `BETWEEN`. Establish a versioned coordinate contract, retain start zero, and define whether a feature represents an anchored base, CpG span, or interval overlap. |
| Window boundary assignment | For starts 1 and 10, width 10 and step 5, the current function reports both sites in the window starting 6. Negative remainder arithmetic assigns the earlier position to a future window. Non-divisible width/step choices also require an explicit grid definition. An optimized implementation must not silently preserve this as intended biology. |
| Read identity | `make_mod_archive(short_ids=TRUE)` truncates identifiers, and `summarize_mod_reads.R:124` groups only by `read_id`, choosing arbitrary sample/chromosome values. Use lossless IDs and a sample-qualified read key, with an explicit policy for multiple alignments. |
| Region filtering of reads | `summarize_mod_reads.R:89–123` assigns an annotation only to its start's 10 kb bucket, missing covered calls in later buckets. An ordinary join also duplicates calls in overlapping annotations. Use interval membership via a semi-join for a union-of-regions filter, or retain distinct region IDs for intentionally per-region results. |
| Invalid logistic results | `.logreg()` supplies a one-row intercept matrix to `glm.fit()` for multiple observations, catches the failure and returns NA. A four-sample probe returned NA where the corresponding valid binomial LRT returned approximately 4.76e-6. The current test allows all-NA adjusted p-values through `na.rm=TRUE`. |
| Wrapper compatibility | `run_mod_analysis.R:93–99` still uses `tmp_db$con` with the new connection structure, and its positional `calc_mod_diff()` call no longer matches the signature. The wrapper fails before analysis in a local probe. Convert wrapper calls to named arguments and test the full workflow. |
| Connection retention | The global connection registry strongly references the same environment that owns the GC finalizer. A probe showed the registry and live connection remaining after the user object went out of scope. Redesign ownership and keep reliable explicit close/error cleanup; connection persistence is otherwise worth retaining. |
| Site identity | `get_mod_cpg_count()` deduplicates start/end without chromosome. All persisted feature keys should include reference assembly, chromosome, coordinates and appropriate context/region identity. |

Version coordinate/schema corrections and provide an explicit migration workflow, as accepted in the interview. Preserve old results and their original coordinate/schema metadata; mark incompatible derived results as requiring recomputation under the new semantics. Do not silently relabel old results as corrected, or call changed boundaries a performance-only change.

## The size of the requested problem

For an **illustrative** whole-genome workload, assume 28 million covered positions per sample, 30 calls per position, and a 3-billion-base coordinate span. These are planning inputs, not measurements of the user's data.

| Quantity | 100 vs 100: 200 samples | 200 vs 200: 400 samples |
|---|---:|---:|
| Raw calls | 168 billion | 336 billion |
| Sample-position summaries | 5.6 billion | 11.2 billion |
| Logical position-offset rows at 100 offsets | 560 billion | 1.12 trillion |
| Dense-grid sample-window rows at a 10 bp step | Up to ~60 billion | Up to ~120 billion |
| Dense-grid sample-window rows at a 1 kb step | Up to ~600 million | Up to ~1.2 billion |

Actual coverage, contigs, sparse gaps and filters change these values. Even with perfect spilling, a request to write every sample at every 10 bp window can require terabytes of output and substantial time. For example, 60 billion records at a hypothetical 64 uncompressed bytes per record is 3.84 TB, before Parquet compression or other files. Ample disk space enables completion, not instantaneous execution.

Provide explicit analysis choices: predefined regions; fixed/non-overlapping windows; coarse discovery followed by boundary refinement; or exhaustive fine-step windows. The maintainer accepts changing the default grid, subject to accurate final boundaries and region-level inference. Benchmark candidate widths/steps and document the selected defaults; preserve an explicitly requested resolution. Refinement requires an appropriate multiple-testing design.

For fine-step differential analysis, support a fused summarize-and-test path that computes sample-window counts for one bounded block, tests them, and retains compact locus results. It can avoid storing tens of billions of sample-window rows while preserving the requested tests. It cannot avoid visiting the sample observations required by each test.

## Proposed architecture

```mermaid
flowchart LR
  A[Immutable CH3 / raw calls] --> B[Per-sample position counts]
  B --> C[Bounded genomic blocks]
  C --> D[Window / region summaries]
  C --> E[Position tests]
  D --> F[Bounded statistical kernels]
  E --> G[Compact locus results]
  F --> G
  G --> H[Global FDR and region collapse]
  B --> I[Bounded QC and plotting]
  J[DuckDB catalog, manifests and job state] --- B
  J --- C
  J --- G
```

### Storage and reusable summaries

- Keep raw CH3 immutable and retain original read identifiers. Add a manifest describing file identity/checksum, sample, schema version, reference assembly, context, row count and genomic bounds. Validate schemas once rather than repeatedly inferring their union.
- Make a portable project folder the preferred scalable packaging option: catalog database, manifests, managed raw files, reusable summaries, durable job outputs and a separately designated scratch directory. Use project-relative paths for managed files; validate relocation. Allow external file references with explicit availability checks and a pack/export operation when a self-contained copy is wanted.
- Support `storage="external"` over CH3/Parquet and `storage="materialized"` in DuckDB. Materialization remains useful for repeated workloads; measure both. Neither path should require loading raw data into R.
- Cache **per-sample position counts once** for a specified filtering policy. Windows and regions consume this cache instead of repeatedly scanning raw calls. Store independent call-code/context counts and eligible coverage; derive fractions and composite labels such as m+h on demand. Do not mix denominators for biologically different target contexts.
- Use sample and chromosome partitioning plus position-sorted row groups as a starting layout. File/row-group statistics must support the actual predicates. For repeated cohort tests, evaluate a compact locus-major cache. Inspect `EXPLAIN ANALYZE` and Parquet metadata before deciding whether a second layout earns its storage cost.
- Benchmark approximately 100k–250k rows per row group and roughly 128–512 MB compressed target files; these are experimental starting points, not universal values. Avoid one tiny file per locus or scheduler job. A logical genomic block need not be a physical directory/file.
- Encode repetitive sample/chromosome/code identifiers compactly, retain safe count widths, and avoid storing both every count and its redundant fraction at all stages. Add samples independently. Through the manifest, mark affected summaries/comparisons as based on older inputs while preserving their data and provenance; recompute only when explicitly requested.

DuckDB supports projection/filter pushdown and row-group pruning for Parquet; partitioning and ordering determine how effective these are. Benchmark pruning and decode costs against materialized DuckDB storage rather than assuming either representation always wins. [Parquet tips](https://duckdb.org/docs/current/data/parquet/tips), [file-format guidance](https://duckdb.org/docs/current/guides/performance/file_formats).

### A single resource controller

The resource contract should cover **all ModSeqR processes together**, not just one DuckDB connection:

`total process memory ≈ parent DuckDB + parent R/Arrow + sum(worker DuckDB + worker R/native buffers) + allocator/runtime overhead`.

For this 24 GB machine, start with an acceptance ceiling of 18 GB aggregate ModSeqR RSS, leaving about 6 GB for macOS and other activity. Adjust to effective available memory; do not count swap as success.

| Execution mode | Starting configuration to benchmark |
|---|---|
| SQL scan/aggregation | One connection, 10–12 GB DuckDB limit, 4 threads, bounded R results |
| R/native model fitting | Two workers initially, each with at most 2 GB DuckDB allowance and a much smaller measured input-buffer limit; parent engine budget 2–3 GB; one SQL/BLAS thread per worker |
| Small-memory stress tests | Explicit 512 MB–2 GB engine limits with disk spill; no reliance on physical-RAM autodetection |

These are separate execution modes, not additive defaults. Start model batches around 100k–250k sample-locus rows, measure actual memory and grow/shrink adaptively. With 200 samples, 250k rows corresponds to about 1,250 complete loci; with 400, about 625. Byte limits and copy overhead, not this starting row count, determine the eventual batch size.

Resolve settings once, validate units, detect unavailable hardware information, respect container/scheduler limits, and persist effective settings. Set `preserve_insertion_order=false` for operations whose results are keyed/unordered. Give workers unique scratch paths; check writability, backing filesystem where detectable, and free space; configure a spill quota and surface disk exhaustion distinctly from RAM exhaustion. Keep restartable artifacts in a durable project location, independent of disposable scratch. Do not assume `tempdir()` is disk-backed: support an explicit scratch setting and prefer a configured disk-backed project/work volume for large jobs.

### Resumable work units

Replace “one chromosome” with a scheduler that bounds estimated input bytes, output rows and operator state. Chromosomes remain partition keys; oversized partitions split further. For fitting, a work unit contains **all selected samples for each owned locus**. Splitting samples without recombining them is not valid for Wilcoxon or beta-binomial fitting.

Each job has a stable input fingerprint, parameters, coordinate ownership range, schema version and status. Write outputs into a run-specific staging table or file, validate, then publish atomically with a manifest update. The old successful result remains available until replacement succeeds. On interruption, resume only incomplete jobs; never append duplicates. Register cleanup before starting expensive exports and use unique staging names instead of purging all user tables whose names start with `temp`.

Release sample/chromosome recovery as the minimum supported checkpoint contract; use the same manifests for within-chromosome work units as soon as available. A durable output is reusable only when its recorded completion and input fingerprint agree. Merely finding a table on disk must not be interpreted as a completed checkpoint.

Expose progress consistently: current stage, sample/chromosome/block, completed versus estimated total work, elapsed time and a cancel/resume path. Add throughput and ETA once enough work has completed; mark estimates as estimates, especially for uneven chromosomes and iterative fitting. Progress must not require repeated full-table counts. Non-interactive runs should emit periodic concise status and a machine-readable run log.

Use one writer for the catalog/database. Workers return file paths and small status records, not entire chromosome result frames. Consume results as they complete with a bounded queue. Share immutable Parquet or use explicitly read-only database stages; current DuckDB permits multiple read-only processes when there is no writer, whereas the existing parent holds a read-write connection. [DuckDB concurrency](https://duckdb.org/docs/current/connect/concurrency).

## Algorithms and function changes

### Sliding windows: highest-priority algorithm change

1. Define an explicit grid origin and half-open interval `[start, start + width)`, including clipping/partial-window rules at contig ends. Validate positive width/step and define the general non-divisible case.
2. Start from deduplicated per-sample position counts. Where the grid permits it, aggregate into aligned step bins, including the number of covered sites, then maintain rolling sums over `width/step` bins. Missing bins contribute zero counts, but zero coverage remains distinguishable from a measured modification fraction of zero.
3. For arbitrary endpoints or sparse positions, use sorted cumulative counts with endpoint lookups, or a two-pointer scan. For a window `[a,b)`, its count is `prefix(b) - prefix(a)`, where `prefix(x)` includes positions strictly less than x. This also applies independently to call-code counts and covered-site counts.
4. Process an owned output range with sufficient context beyond its edges: forward windows need up to `width-1` bases of right context. Emit each output key exactly once. Prefer small sample batches for summary-only jobs; feed complete locus blocks to statistical jobs.
5. Prototype in SQL first. If profiling shows SQL endpoint joins/window state dominate, implement the rolling/two-pointer kernel in C++ or Rust over ordered batches. For sorted inputs, target approximately O(positions + emitted windows), versus the existing O(positions × offsets) logical work. Sorting and I/O still have costs.
6. Support explicit materialization of all sample-window results, and the fused summarize/test path for large comparisons. Estimate output size before committing to exhaustive materialization.

A sparse implementation must still emit empty/intermediate bins when they affect requested windows. Avoid constructing an enormous dense genome-by-sample matrix just to remove the cross join.

### Region discovery, boundary refinement and fragment classification

Treat discovered regions as stretches of consistent CpG behavior. Start with a configurable coarse window scan, group compatible candidate windows, then inspect finer windows or position-level evidence around candidate boundaries and internal changes. Keep the algorithm independent of CpG-density heuristics initially; minimum evidence requirements are a separate coverage/confidence concern. Keep annotation-driven summarization available independently.

Accurate boundaries and trustworthy final region significance are both acceptance requirements. Recompute final region summaries from unique eligible observations inside the final interval, rather than averaging overlapping windows. Evaluate a statistically justified discovery/refinement procedure before labeling its outputs with region-level FDR; recomputing a p-value after data-driven boundary selection is not by itself an accepted solution. Record the discovery grid, refinement parameters, final boundaries and inference procedure with the result.

For fragment classification, join raw per-CpG calls to the selected final regions and score only the CpGs inside them. Do not compare a whole-fragment modification fraction to a region reference when that fraction includes outside CpGs. Retain per-region evidence for inspection, then combine informative votes into one final label per sample-qualified fragment. Outside CpGs do not vote. Conflicting or insufficient evidence can produce `unknown`; make vote weights, minimum evidence, ties and abstention rules explicit and versioned. Avoid counting the same CpG as multiple independent votes merely because reference regions overlap.

Validate refinement against short-fragment classification, not only overlap with a reference region set. Fixtures should include fragments crossing either boundary, fragments with informative inside CpGs and different outside CpGs, multi-region overlaps, and contradictory evidence. Changing only outside CpGs must not change the classification. Existing voting rules and representative classifier examples should guide calibration before release.

### Differential analysis: preserve inference while reducing allocation

| Method/stage | Planned execution |
|---|---|
| Input validation and coverage | Manifest/SQL `DISTINCT`; validate one row per sample-locus, disjoint sample groups and valid counts. Compute coverage eligibility once per block and filter before expensive fitting. Preserve existing documented coverage definitions unless intentionally versioned. |
| Wilcoxon | Keep per-locus midranks, ties and continuity correction in SQL; use `INSERT … SELECT` directly into output, without a result collect/write round trip. Bound input loci per job. Validate against R's specified approximate test. |
| Welch / proportion / quasi-binomial | Reuse block-level SQL aggregates; keep only the sufficient statistics needed for each method. Replace or rigorously validate distribution approximations, especially extreme tails. Block the genome-wide grouping rather than relying on one large CTE. |
| `fast_fisher` / `r_fisher` | Aggregate count tables in SQL, fetch bounded batches, and append bounded results. Document that `fast_fisher` is a doubled minimum mid-tail calculation, not numerically identical to R's two-sided exact Fisher test. Preserve methods explicitly. |
| Logistic regression | Fix the existing invalid null design. For the current two-group, no-covariate binomial model, evaluate the equivalent closed-form likelihood-ratio calculation from pooled counts rather than fitting two GLMs at every locus. Covariates need an appropriate batched solver. |
| Beta-binomial | Collect complete bounded loci in numeric buffers rather than chromosome data frames; prebuild sample/group design information. Cache parameter-independent terms such as `lchoose(n,x)` per locus, avoid repeated string grouping, and benchmark a compiled log-likelihood with analytic derivatives and warm starts. Report convergence and failure flags; do not treat optimizer failures as valid p-values. |
| Empirical-Bayes beta-binomial | Retain the two-stage concept, but compute dispersion summaries blockwise and materialize a compact lookup. Estimate the prior over the declared complete analysis universe, then fit blocks using that same prior. Do not estimate a different prior independently in each chunk. Evaluate the pooled variance/mean-depth estimator under covariates, group effects and unequal coverage before promoting it. |
| BH correction | Retain global correction across the declared family. Sort a narrow `(locus_id, p_value)` result, calculate suffix minima with correct ties/NULL handling, then join adjusted values back. Do not correct each chromosome separately. Avoid sorting the entire wide result table again merely for display. |
| Collapse windows | Operate on compact significant results, partition by chromosome with explicit boundary reconciliation if subdividing further. Preserve direction rules; use running maximum endpoints if variable-width intervals are supported. Do not claim an average of overlapping window fractions is the same as recomputing a region fraction from unique calls. |

The statistical choice is a scientific decision, not a memory workaround. Pooled Fisher/proportion tests do not model biological replicate variability. Preserve sample-level observations for replicate-aware methods. The beta-binomial likelihood is evaluated explicitly, but its chi-square LRT calibration is asymptotic; avoid calling the entire inference procedure “exact.” Validate null calibration, power, extreme tails, heterogeneous depths and covariate confounding. Correlation between two methods' p-values is insufficient validation.

Add first-class sample metadata and an explicit design/contrast interface for independent groups, pairing, repeated measurements and covariates. Design construction and identifiability checks should happen once per analysis where possible, with locus-specific missingness handled explicitly. Paired/repeated samples require an appropriate dependence model; adding a covariate to an independent-observation test is not automatically sufficient. Stage these capabilities and clearly reject unsupported designs rather than silently treating repeated observations as independent. Validate each supported model separately while reusing the same block runner and result contract.

In the local repeated-locus probe, 50 beta-binomial fits took 0.156 seconds at 100-vs-100, about 3.12 ms per locus. **Arithmetic illustration only:** sustaining that cost for 28 million loci would require about 24 CPU-hours just for fitting, excluding reading, grouping, export and FDR. Difficult loci can cost more. This explains why a compiled/batched kernel and a sensible feature universe matter even after memory is fixed.

Any screen-and-refine analysis must declare how selection and multiple testing are handled. Running an inexpensive test, retesting only its significant hits, and applying BH only to those selected hits is not an automatic substitute for the original full analysis.

### Remaining public functions

| Functions | Change required |
|---|---|
| `make_mod_archive`, `make_mod_db` | Versioned schema/manifest, lossless IDs, unique file mapping, explicit row groups, optional external storage, incremental/resumable import; avoid dropping all existing tables before a build succeeds. |
| `summarize_mod_positions` | Compute reusable counts in bounded sample/genomic blocks; preserve valid coordinates, types and context; replace ignored batching controls with a real resource contract. |
| `summarize_mod_regions` | Reuse position counts. For additive anchored-position summaries, evaluate cumulative-count endpoint queries; otherwise use a profiled interval join or sweep. Preserve empty-region and overlapping-region semantics. Bound annotation input, and avoid re-reading raw calls for every annotation batch. |
| `summarize_mod_reads` | Group by sample-qualified lossless read identity, retain explicit alignment policy. Use sample/read-hash partitions or merge partial read aggregates; genomic tiling alone must not split reads without reconciliation. Correct region membership. |
| `classify_mod_reads` | Score only CpGs inside final regions, retain auditable region evidence, and combine voting evidence into one fragment label with an explicit `unknown` outcome. Restrict chromosomes/regions early and prevent unintended evidence duplication in overlaps. |
| `filter_mod_table`, `trim_mod_reads` | Offer lazy views for reusable filtering; materialize when requested/beneficial or needed as a durable checkpoint. Replace double full-table copying in filter with one staging write and atomic publish. Mark dependent results as based on older inputs without deleting or automatically rebuilding them. |
| `rename_mod_samples` | Rename metadata IDs/labels where possible instead of rewriting billions of rows. Validate uniqueness and update dependent metadata consistently. |
| `get_mod_stats`, database/table info and CpG counts | Consolidate scans; keep site-count distributions and thresholds in SQL. Use cached manifest metadata for routine status, with explicit exact recomputation. Include chromosome/context in identities. |
| Coverage/fraction/volcano/density plots | Return database-computed bins and small summaries; make approximation or sampling explicit. Replace full-input KDE with bounded sampling or binned density. SQL-side volcano summaries are worth retaining. |
| Correlation/PCA | Choose reproducible locus IDs first, fetch those loci across samples, and reuse the same QC panel. Make sample/feature normalization and missingness explicit. For exact full-data correlation, accumulate pairwise counts/sums/cross-products in blocks; this saves memory but still costs O(loci × samples²). For PCA, evaluate block matrix products with a samples×samples Gram matrix or truncated methods; do not retain all loadings by default. |
| `get_mod_table`, `run_mod_dplyr` | Keep explicit collection available, but add projected columns, filters, row/byte limits, iterators and lazy return modes. Large collection must be intentional. Bound previews and `last_result`. |
| `export_mod_table`, `run_mod_analysis`, `run_mod_qc` | Retain SQL `COPY`; add partitioned Parquet export and make full CSV output optional. Fix connection/signature propagation, pass common resource options, reuse QC work, expose progress and resumability. |
| Connection/cleanup helpers | Single resolved budget, robust explicit cleanup, corrected lifetime ownership, run-specific staging and accurate documentation of temporary tables/checkpoints. |

Named tables must obey one contract across all these functions: an explicit input/output name is honored by every nested call; derived table type comes from metadata/schema rather than a fixed name; dependencies reference immutable result versions; overwrite behavior is explicit and atomic. Expose whether a result is current, based on older inputs, incomplete, or failed, with a human-readable reason. Apply the same lineage rules to reference regions used for classification.

DuckDB has specialized inequality-join support, so region joins should be profiled before replacing them with a different engine. The join plan and unavoidable overlap cardinality both matter. [DuckDB range joins](https://duckdb.org/2022/05/27/iejoin).

## Delivery sequence and acceptance gates

Estimates below are rough engineering effort for one experienced developer, excluding long production-data validation. They are planning ranges, not delivery promises.

| Phase | Scope | Effort | Gate before proceeding |
|---|---|---|---|
| 0 — establish a valid baseline | Choose integration commit; fix hidden sample collection, file mapping, invalid GLM/wrapper calls, coordinate/key contract and missing core-count fallback; capture a real failing workflow | 3–5 days | End-to-end fixture succeeds; known invalid cases fail clearly; input/output counts and sample identity agree |
| 1 — shared execution layer | Global resource budget, durable project storage, effective settings, job manifests, byte-sized blocks, bounded queues, atomic writes/restart, result lineage and progress | 1–2 weeks | Sample/chromosome interruption resumes identically; tiny-memory jobs spill to the configured disk; total worker RSS stays within budget; old results are preserved and marked |
| 2 — positions and windows | Reusable position cache, rolling/prefix algorithms, block context, candidate default grids, boundary-refinement prototype, output-size estimates and fused summary/test input | 1–2 weeks for core windows; refinement validation may extend this | Exact integer counts versus a simple reference across randomized boundaries; the default 100-offset cross product is absent; refinement has explicit biological/inference criteria |
| 3 — statistical execution | SQL insertion, prefiltering, bounded kernels, global narrow-table BH, compiled beta-binomial pilot, EB integration on shared scheduler | 2–3 weeks | Batch size/worker count do not change results beyond declared numeric tolerance; statistical calibration and convergence tests pass |
| 4 — all-function resource consistency | QC panel, database plot bins, region-only voting classification, consistent named tables, metadata and Parquet exports, documentation and project migration | 1–2 weeks for resource consistency; classifier calibration may extend this | Ordinary QC/printing/export does not collect full cohort tables; named tables work end to end; outside-region CpGs cannot change a fragment label; project relocation succeeds |
| 5 — release qualification | Real-file benchmarks at 100-vs-100 and 200-vs-200, failure recovery and cross-platform checks | 1–2 weeks plus data runtime | Published capacity envelope, memory/scratch peaks, completion times and unsupported/expensive modes |

Phase 2 can begin once the coordinate contract and minimal Phase 1 block runner exist. A full rewrite should not block delivery of the immediate sample-validation fix or the window algorithm improvement.

The original effort ranges cover core scalability engineering. Trustworthy adaptive region inference and the complete paired/repeated-measures model suite need separate statistical-method validation milestones; their effort is not established by this review. Do not make initial crash fixes wait for all desired statistical designs, or describe an unvalidated design as supported.

## Benchmark and correctness program

Use an isolated benchmark database and real anonymized CH3 data supplied by the maintainers, plus a reproducible synthetic generator. Do not benchmark by collecting all synthetic raw calls in R.

1. **Scale dimensions:** 5-vs-5, 25-vs-25, 100-vs-100 and 200-vs-200; whole genomes and single-large-contig cases; varying depth, sparse coverage, uneven samples and heavy interval overlap. Exercise 1 kb/10 bp defaults, non-overlapping windows, irregular widths/steps, positions and annotations.
2. **Separate stages:** import, position cache, windows/regions, eligibility, each test, BH, collapse, QC and export. Record wall/CPU time, rows processed/emitted, peak **aggregate** RSS including workers, DuckDB buffer/spill metrics, scratch peak, bytes read/written and final size. Inspect operator cardinalities and filter pushdown. Distinguish cold-cache and repeat runs.
3. **Memory gate:** normal reference-machine jobs stay under the proposed 18 GB aggregate RSS ceiling. With a fixed batch budget, increasing the cohort primarily increases the number of jobs, not the maximum collected input. Measure unavoidable sample-sized design/matrix costs explicitly. Test disk-full and cancellation recovery without risking the user's real databases.
4. **Window/region correctness:** brute-force small references with positions at zero, exact boundaries, negative-offset situations, partial contigs, missing bins, duplicate loci, all supported modification contexts, overlapping intervals and intervals spanning work units. Integer counts must match exactly under the declared coordinate policy.
5. **Statistics:** compare reference test implementations on degenerate and ordinary inputs; assert expected finite p-values, NULL preservation, ties, group sizes and sample identity. Check serial/parallel equality, prior invariance, global BH against `p.adjust`, optimizer convergence and synthetic null calibration. Use tolerances appropriate to p-value tails, not only overall correlation.
6. **Restart/incremental correctness:** interrupt after some jobs finish, restart, add samples, replace a source file, change a filter and rerun a contrast. Verify correct marking of affected older results without automatic rebuilding/deletion, no duplicated rows and preservation of prior successful outputs. Check relocation of a portable project and custom named tables through the full workflow.
7. **Capacity claims:** require completed representative 100-vs-100 and 200-vs-200 runs for the supported feature modes. Report exhaustive 10 bp output separately. Fit runtime projections to measured work rather than claiming every whole-genome mode will finish interactively.

Initial performance targets: eliminate the logical offset multiplier; cut whole-input R transfers to metadata/bounded batches; demonstrate a window-kernel improvement on representative data, with an initial engineering target of at least 3× versus the integration implementation; and avoid material regressions in small workflows. Revisit speed targets after a real failing dataset is profiled. Memory and correctness gates are mandatory even if a particular query becomes slower while spilling.

Additional interview-driven gates: biologically consistent discovered regions with accurate edges; a justified region-significance procedure; region-only fragment voting with auditable abstentions; progress on all long stages; and model-organism fixtures including one disproportionately large contig. No fixed wall-time service target was requested.

## Architecture alternatives

| Option | Assessment |
|---|---|
| DuckDB + structured CH3/Parquet + R | Recommended default. Fits embedded analysis and the existing format. Requires the changes above regardless of language. |
| Add C++ or Rust numerical kernels | Recommended selectively after profiling. C++/Rcpp can be a low-friction route for R numerical integration; Rust is also viable if maintainability and existing team expertise favor it. Batch calls and typed buffers matter more than replacing R syntax alone. Verify packaging/toolchain implications in a separate implementation spike. |
| Arrow-centered streaming | Useful for dataset ingestion and batch interchange; it does not by itself provide a whole-process memory guarantee for joins, grouping or statistical fitting. |
| Per-sample DuckDB files | Worth benchmarking for isolation and incremental preprocessing. Cohort tests still need bounded cross-sample reads, with more connection/catalog complexity. |
| Server or distributed engine | Reconsider only after profiles show that unavoidable data volume/throughput exceeds the single-machine target, or shared concurrent service access becomes a requirement. Distribute independent sample/block jobs first. A server migration cannot fix repeated R collection, duplicate calls, or an unnecessary window expansion. |

The decision to change engines should be based on the same representative workload, semantics and resource accounting. No alternative-engine benchmark was performed in this review.

## Local evidence and limitations

- Installed the isolated integration snapshot into a temporary R library. Diagnostic environment: R 4.6.1, DuckDB R 1.5.4.3, Arrow 24.0.0, dplyr 1.2.1 and dbplyr 2.6.0.
- Ran the existing integration tests using the package-aware loader: **94 passing expectations, zero failures/errors, one skipped parallel test, across 36 test cases**. The sandbox prevented opening the worker server socket, so this run does not validate parallel execution.
- The sandbox also caused `parallel::detectCores()` to return NA. For the successful suite run only, mocked it to the observed eight cores. RAM autodetection could not query sysctl in the sandbox and used the package fallback. Diagnostic probes instead supplied explicit small memory/thread settings. The first unadapted test invocation encountered environment/default-detection and test-loading failures; it is not represented as a clean pass.
- Existing tests are small and lack dedicated window-scale coverage. The invalid GLM probe passes beyond the suite's weak all-NA allowance, demonstrating that a green suite alone is insufficient.
- [Diagnostic results](probe-results.txt) contain the sample-name transfer, rolling-window timing/equivalence, duplicate import, boundary, QC sampling, GLM, fitting-cost, temporary-spill, wrapper and connection-lifetime probes. [Probe source](probes.R) is included for reproducibility. [Test summary](test-summary.csv) records the package-suite outcomes.
- No actual failing user dataset or OOM trace was available. Consequently, the mechanisms are grounded in code and small reproductions; their relative shares of production wall time and memory remain to be measured. No production data was modified, no large-memory stress test was run on the laptop, and no whole-genome speedup is asserted.

The first implementation milestone should deliver the hidden-collection fix, validated coordinate behavior, a byte-bounded window runner and a rolling-window prototype against a real failing dataset. That directly addresses the reported crash while establishing the machinery needed for scalable statistical tests.
