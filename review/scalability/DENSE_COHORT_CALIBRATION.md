# External storage, dense fragments, beta-binomial recovery and calibration

This follow-up addresses the four requested qualification steps using synthetic
data on the Apple M3 MacBook Air (24 GiB RAM, eight CPU cores). Analysis code is
from `10c4823`; this follow-up adds reproducible experiments and corrects model
documentation, without changing statistical algorithms or automatic selection.

## External drive

The BigData drive was accessible at the start of this run. Its previous stalled
directory operations did not recur; their original cause is not established.
The mounted device reports an 8 TB external PCIe SSD, ExFAT, with approximately
487 GB free initially. All writes use the dedicated
`/Volumes/BigData/ModSeqR-benchmark-2026-09-14` directory.

A 16 GiB sequential probe used macOS `F_NOCACHE`, checked the complete contents
with SHA-256 after each read, and removed its data file afterward. Writing plus
`fsync()` took 7.595 s (2,157 MiB/s). The two reads, including checksum computation,
took 19.353 and 13.995 s (847 and 1,171 MiB/s). These are short-run observed
throughputs, including software overhead; they are not specifications for the
drive or a sustained thermal test. Hardware caches may still contribute.

A 15-million-row sort with a verified 128 MB DuckDB setting spilled
1,360,265,216 bytes to the external directory and completed in 7.459 s. The
same query on internal scratch completed in 6.562 s with 1,245,085,696 bytes of
peak spill. Both returned exact expected aggregates. These single trials use
normal OS caching for DuckDB files and overlapped some calibration work; the
small timing difference does not establish a general device ranking.

The profiler reported 256,049,152 peak buffer bytes in each sort, exceeding the
configured limit. A DuckDB memory setting is not a process RSS ceiling: some
operations allocate memory outside the buffer manager. See the official
[memory-limit guidance](https://duckdb.org/docs/current/guides/performance/oom).
The experiment records both the requested limit and observed profiling values.

An initial in-memory sort was discarded: the new harness had passed `config`
to `dbConnect()` rather than the DuckDB driver constructor, leaving the limit
and scratch settings at their defaults. The corrected harness checks effective
settings and requires positive measured spill. The same call pattern was
corrected in two earlier standalone benchmark helpers; package-managed
connections already configured their driver correctly. Rechecking the earlier
999,991-locus statistical output under the corrected limit preserved its GLM/BH
validation results.

Artifacts: `external-drive-io.csv`, `external-drive-spill.csv`,
`benchmark-drive.py`, and `benchmark-drive-spill.R`.

## Dense physical cohort

The fixture contains 400 independently generated samples (200 cases, 200
controls) over four 5 Mb coordinate intervals named chr1, chr2, chr21 and chr22.
It covers 20 Mb in total, not complete chromosomes or a complete human genome.
The CpG coordinates are synthetic rather than derived from reference sequence.

Within 5 kb regions, CpG spacing is 20, 75 or 180 bp with probabilities 0.2, 0.5
and 0.3; 5% of regions have no CpGs. Per-sample target coverage varies between
5 and 25 (centered around 12), fragment-start density varies by region, and 5%
of donor/region combinations are missing. Fragment lengths mix short fragments
around 167 bp (20%) and lognormal long fragments with median 2 kb (80%), capped
at 15 kb and truncated at interval boundaries. Shared fragment states correlate
calls along a fragment. Donor-region modification propensities have dispersion
0.05, and 20% of regions have an underlying case/control mean shift of 0.1 with
mixed direction. A 5% call-state flip and a synthetic 5hmC split add variation.

This is an engineering generator with spatial fragment structure, not a
sequence-, alignment- or ONT-error simulator. Its `read_position` records a
genomic-relative offset; synthetic flags do not establish strand-aware sequence
fidelity. Region truth is retained for reproducibility, but overlapping-window
p-values from this cohort are not used as independent calibration experiments.

Each sample has its own encoded CH3 file. A binned fragment/CpG join reduced
pilot generation from 39.1 to 2.9 seconds; its output was byte-identical to the
direct interval-join pilot (3,917,559 calls, SHA-256
`0b485e54b09b85a63c0ca2b41631e33605eba3b54052068184cc2ef6126dc9b7`).
Generation uses three processes, each with two engine threads, a 2 GB engine
allowance and separate scratch. Subsequent stages run one R process with two
engine threads, a 4 GB engine limit, an 8 GB total-memory guard, 256 MB numerical
batch planning, 1 Mb preparation blocks and up to 32 GB scratch. Raw calls remain
external; count summaries and checkpoint/layout files persist beside the database.

Windows are 1 kb wide with a 100 bp step, exercising overlapping-window
amplification, missing regions, dense CpG stretches and truncated fragments.
The benchmark validates counts against generated inputs, unique window keys,
selected direct position and raw-call range sums, and complete global BH values.

## Calibration design

`calibrate-statistics.R` simulates 100 independent experimental families for each
of 15 scenarios. Each family has 250 null loci and 100 alternatives, split equally
between 5- and 10-percentage-point effects. In total there are 525,000 simulated
loci and three tests per locus: compiled beta-binomial, pooled logistic, and an
independent donor-level Welch reference. Failed fits remain failures and count
as non-rejections in power and null-rejection denominators. BH is applied within
each family to finite p-values, preserving the package/R missing-value policy.

Matched scenarios cross 20 or 200 donors per group, dispersion 0, 0.05 or 0.2,
and mean coverage 10 or 50. Baseline means vary across loci. Coverage follows a
negative-binomial/lognormal mixture with 10% independent dropout. Three further
200-vs-200 scenarios stress unequal group dispersion plus coverage imbalance,
five correlated calls per independent sampling unit, and coverage related to
modification in opposite directions across groups.

Null-rejection intervals are exact binomial 95% intervals across independent
null loci. FDR is estimated as mean false-discovery proportion across the 100
families, with its Monte Carlo standard error retained. These simulations do not
include every source of assay error, batch effects, pairing or cross-locus donor
correlation, and do not by themselves validate a real experiment.

The shared-dispersion assumption is specific to the current ModSeqR test.
Other beta-binomial implementations can model group dispersions separately;
see the `equal.disp` option in the official
[DSS manual](https://bioconductor.org/packages/release/bioc/manuals/DSS/man/DSS.pdf).
Its existence does not establish interchangeability or performance of DSS here.

## Calibration findings

The following are rejection percentages among 25,000 null simulated
loci per scenario, at a nominal 5% threshold. These are conditional on the stated
generating models, not estimates from real donors.

| 200-vs-200 scenario | Beta-binomial | Pooled logistic | Donor Welch reference |
|---|---:|---:|---:|
| Shared dispersion 0.05, coverage 10 | 5.12% | 12.89% | 4.90% |
| Shared dispersion 0.05, coverage 50 | 4.88% | 33.97% | 4.90% |
| Shared dispersion 0.20, coverage 50 | 5.10% | 60.62% | 4.73% |
| Dispersions 0.02/0.20 and coverage 50/10 | 40.00% | 29.00% | 5.38% |
| Five correlated calls per sampling unit | 6.72% | 48.40% | 4.90% |
| Informative coverage | 12.07% | 80.99% | 5.02% |

For the matched dispersion-0.05/coverage-50 scenario, the beta-binomial 95%
null-rate interval is 4.62–5.16%; the pooled-logistic interval is 33.38–34.56%.
With unequal group dispersion and coverage, the beta-binomial interval is
39.40–40.61%, and Welch's interval is 5.10–5.66%. Thus Welch is substantially
more robust here, but even its small inflation is measurable in that stress test.

Mean BH false-discovery proportions at a 5% threshold were:

| Scenario | Beta-binomial | Pooled logistic | Donor Welch reference |
|---|---:|---:|---:|
| Shared dispersion 0.05, coverage 50 | 3.60% | 40.41% | 3.54% |
| Unequal dispersion and coverage | 48.23% | 36.39% | 4.60% |
| Correlated calls | 5.61% | 52.54% | 3.65% |
| Informative coverage | 11.76% | 69.29% | 3.52% |

For matched dispersion 0.05 and coverage 50, unadjusted power for five-point
effects was approximately 29% at 20-vs-20 and 97% at 200-vs-200 for beta-binomial,
versus 25% and 97% for Welch. Higher apparent pooled-logistic power comes with
the inflated false-positive rates above, so it is not a fair performance gain.
At 20-vs-20 with true nonzero dispersion, beta-binomial null rejection ranged
from 5.64% to 6.09%, showing finite-sample inflation even under its generating
model. This experiment does not validate the previous claim that the test is
automatically appropriate for two to four replicates; that claim was removed.

![Simulated null rejection and power](calibration-results.png)

Artifacts retain all scenarios, confidence limits, family-level false-discovery
proportions, power and fit flags: `statistical-calibration.csv`,
`calibration-scenarios.csv`, `calibration-families.csv` and
`calibration-fit-status.csv`. Welch is an independently calculated donor-level
reference here; this is not a new package default or a universal recommendation.

### Numerical qualification and a boundary defect

Independent checks used R GLMs, `t.test()` and a multi-start R beta-binomial
optimizer on 74 retained simulation examples. Near zero dispersion, the R
reference uses a log1p recurrence to avoid cancellation in large log-beta terms.
All GLM and Welch comparisons agreed within 6.92e-12 and 5.53e-14 respectively.
Of 50 interior beta-binomial examples, 48 had a converged reference, with maximum
p-value difference 4.07e-6; two reference optimizations remain unresolved.
All 15 selected native `nonconverged` examples had a converged alternate reference.

Nine native boundary examples were also checked. One differs by 0.01068 in
p-value: native 0.56560 versus independent 0.57628. This is a reproducible
optimizer-convergence defect, not evidence that all boundary fits are accurate.
Reproducing the native optimization shows a nominally successful null fit with
maximum absolute gradient 0.01537 and dispersion 4.28e-5, while the better
solution is near the 1e-6 bound. Tightening only the objective stopping tolerance
led to line-search failures. A stable near-boundary likelihood and stronger
convergence checks need separate implementation and requalification.

Across all 525,000 simulations, 2,925 native beta-binomial fits retained missing
p-values. Failure rates were 1.28–2.82% in the zero-dispersion scenarios. No missing
p-values were replaced by successful results in the calibration calculations.
The fixture and diagnostic are committed in
`fixtures/beta-boundary-calibration.R`, `diagnose-beta-boundary.R`,
`beta-boundary-diagnosis.csv`, and `calibration-reference-validation.csv`.

These findings support retaining donor-level variation in inference. They also
identify two distinct follow-ups: numerical reliability near the binomial
boundary, and model robustness to unequal dispersion and informative coverage.
A fast, restartable beta-binomial pipeline alone does not resolve either issue.

## Dense-cohort completion measurements

Generation completed with 400 files, 1,558,202,663 calls, 48,175,192 generated
fragments and 11,575,458,359 source bytes (10.78 GiB). The three-worker generation
pass took 11.4 minutes; two pilot files already existed, so this is the time for
the remaining 398 files, not a fresh 400-file generation time. In three profiled
samples, approximately 94% of represented fragments contained multiple calls,
and approximately 80% of fragments with at least five calls had modification
fractions at most 0.1 or at least 0.9.

The import retained 1,558,202,481 calls. The 182 exclusions came from fragments
truncated below the explicit 50-base minimum at interval ends. An initial
validation correctly failed when its reference counted these unfiltered calls;
the independent reference now applies the declared import thresholds (read
length 50, call probability 0.9 and base quality 10). Analysis outputs did not
change. Every file's raw count matches its generator record, every retained
sample count matches its position summary, and all 400 source checksums are
distinct and verified.

The resulting tables contain 132,460,999 sample-position rows and 73,255,636
sample-window rows. All window keys are unique. Sixty-five selected windows,
including interval and region boundaries, match direct position sums and
independent raw-file counts. All global BH values match R's explicit BH
calculation. Of 191,348 beta-binomial loci, 191,336 have `fit_status = "ok"` and
12 remain `nonconverged`. An `ok` flag is not proof of numerical accuracy, as
the separate boundary diagnostic above demonstrates.

| Stage | Function elapsed time | Whole-process peak RSS |
|---|---:|---:|
| Register external CH3 files | 41.69 s | 2.70 GiB |
| Reusable position summaries | 401.33 s (6.69 min) | 4.44 GiB |
| Overlapping windows from positions | 447.63 s (7.46 min) | 3.10 GiB |
| Beta-binomial, 200 vs 200 | 250.89 s (4.18 min) | 1.89 GiB |
| Resume beta-binomial with 512 MB engine setting | 277.43 s (4.62 min) | 1.27 GiB |

Timing uses each analysis function's elapsed interval; RSS comes from macOS
`/usr/bin/time -l` over the entire R process, including startup and reporting.
RSS is distinct from the OS peak physical-footprint counter, which is also saved.
Fresh import, position, window and baseline beta-binomial stages took 19.0 minutes
combined, excluding generation and independent validation. The full validation
process peaked at 4.91 GiB RSS. The source files fit within physical RAM, and OS
caches were not flushed between these stages; these are not cold-cache cohort
measurements. Extrapolation to a complete genome needs additional measurement.

For recovery, a separate `beta_restart` output was killed after three numerical
batches had committed. The snapshot contained four job records and 16,107 result
rows. Resuming with a 512 MB engine setting retained every saved job and result.
A bidirectional, all-column `EXCEPT ALL` comparison found zero differences from
the uninterrupted 191,348-row output, including statuses, missing values and BH
values. The baseline's recorded content signature also remains valid. The
277.43-second recovery time excludes the killed process's 34.32 seconds.

Persisted numerical batches contain 6,602–6,603 loci under a 256 MB numerical
budget. The planner accounts for 400 sample rows per locus, estimated row width
and method workspace; the saved baseline plan estimates 255,985,104 peak bytes
for 6,603 loci. This estimate is a numerical working-set allowance, not total
process memory. Lowering the engine limit leaves that separate numerical budget
unchanged. Approximately half-second scratch sampling observed 48.63 MiB during
recovery and 1.82 GiB during validation. These are sampled file-size peaks, not
exact profiler peaks; baseline beta sampling covered only its latter portion.

Detailed artifacts: `dense-cohort-validation.csv`, `dense-cohort-fit-status.csv`,
`dense-cohort-fragment-profile.csv`, `dense-cohort-timings.csv`,
`dense-cohort-memory.csv`, `dense-cohort-recovery.csv` and
`dense-cohort-sampled-spill.csv`. The external dataset, persistent summaries,
checkpoints and raw validation files are retained under
`/Volumes/BigData/ModSeqR-benchmark-2026-09-14/dense-400`.

## Reproduction and validation scope

The measurements used R 4.6.1, DuckDB R 1.5.4.3 and the installed analysis code
from `10c4823`. Use an installed ModSeqR library through `R_LIBS` if it is outside
the default library search path. On macOS, run the following with a dedicated
data directory and a separate log directory:

```sh
python3 review/scalability/run-fragment-benchmark.py DATA_DIRECTORY LOG_DIRECTORY
Rscript review/scalability/validate-fragment-recovery.R DATA_DIRECTORY
Rscript review/scalability/profile-fragment-cohort.R DATA_DIRECTORY
```

The orchestrator deliberately kills only its own beta-binomial child after a
committed checkpoint, then resumes it under the lower engine allowance. The
independent final comparator is a separate command. Completed-stage markers
allow restart; use a new data directory when changing the analysis version or
generator parameters. Persisted parameters prevent incompatible fixture reuse,
but markers do not automatically invalidate themselves on source-code changes.

Drive and calibration reproduction commands are documented at the tops of
`benchmark-drive.py`, `benchmark-drive-spill.R`, `calibrate-statistics.R`,
`validate-calibration-reference.R`, `diagnose-beta-boundary.R` and
`plot-calibration.R`. The raw data and bulky private logs are not committed.
This follow-up exercised the new benchmark and independent validation scripts;
it did not rerun the full package regression suite. Production statistical code
is unchanged; the package edits correct documentation of its assumptions.
