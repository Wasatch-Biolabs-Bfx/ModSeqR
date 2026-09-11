# Direct logistic and compiled beta-binomial tests

Implemented on `codex/scalability-foundation`, following commit `1113ec4`. Both changes use the existing complete-locus scheduler, named outputs, atomic publication and global BH correction. Public `calc_mod_diff()` arguments are unchanged.

## Logistic regression

For the existing intercept-plus-group binomial model, the fitted alternative probabilities are the two pooled group fractions; the null probability is the pooled fraction across both groups. The difference between the fitted log likelihoods therefore depends only on the modified and total counts in each group. SQL produces these counts and the existing per-sample descriptive summaries. A vectorized R calculation evaluates twice the likelihood gain and uses R's chi-square survival function with one degree of freedom.

There are no per-locus GLM fits and no collection of all sample observations into R for this method. Zero-count log terms use their mathematical limit, and `log1p` preserves small differences near the null. The reported `meth_diff` remains the difference between unweighted sample-average fractions, matching the previous public output; the binomial test itself uses read-count weights. This optimization does not add covariates, biological overdispersion, pairing or repeated-measures support.

## Beta-binomial

One C++ call processes a complete bounded batch. Observations are sorted by locus, group and sample, with integer offsets delimiting each locus. The native routine fits the same two models: a common mean under the null versus two group means under the alternative, with one shared dispersion parameter in each model.

The implementation uses R's documented L-BFGS-B interface and math functions. It supplies analytical gradients, caches parameter-independent `lchoose` terms, shares likelihood/gradient evaluations at the same parameters, and releases each optimizer workspace before moving to the next locus. It uses the existing process workers rather than creating native threads that call R's API. Rcpp unwind protection covers optimizer errors and interrupts.

The effective parameter bounds remain `mu ∈ [1e-12, 1-1e-12]` and `phi ∈ [1e-6, 1-1e-6]`, now enforced as optimizer bounds rather than clipping inside an unconstrained objective. The iteration allowance increases from 100 to 200. A failed alternative or one with a lower likelihood than the null is retried from the fitted nested null. Fit failure is reported explicitly instead of silently returning a p-value from an unconverged fit.

Additional beta-binomial result columns are `lrt_stat`, `fit_status`, `null_convergence`, and `alt_convergence`. Status values:

| Status | Meaning and p-value behavior |
|---|---|
| `ok` | Both fits converged; ordinary asymptotic likelihood-ratio p-value. |
| `boundary` | Both fits converged and fitted alternative dispersion is at a bound; p-value retained for inspection. |
| `constant` | Every informative call is unmodified, or every call is modified; statistic 0, p=1, effect 0, dispersion undefined. No optimizer convergence code is assigned. |
| `invalid_counts` | Nonfinite, missing, negative, noninteger or inconsistent counts; p-value and numerical summaries missing. |
| `missing_group` | A group has no positive depth; p-value missing. Existing sample-count filters can subsequently remove a locus with no rows for a group. |
| `nonconverged` | At least one fit did not converge or returned a nonfinite objective; p-value missing. |
| `non_nested` | The alternative remains worse than the null beyond numerical tolerance after retry; p-value missing. |

The chi-square calibration remains asymptotic. Faster fitting and agreement with the reference implementation do not establish calibration for every sample size or experimental design.

## Measurements

Machine: Apple M3 MacBook Air, 24 GB RAM. R 4.6.1, Rcpp, DuckDB R 1.5.4.3, optimized package installation. The fixture contains 1,000 varied loci, 100 cases and 100 controls, variable depths and beta-distributed sample fractions. Full workflows use two chromosomes, 250 loci per batch, one R process and a 512 MB DuckDB allowance with two SQL threads. They include database staging, numerical testing, output writes and global BH correction.

| Stage | Previous implementation, seconds | New implementation, seconds | Observed speedup |
|---|---:|---:|---:|
| Logistic calculation, including grouped-count preparation | 0.493–0.513 | 0.009–0.010 | 49–57× |
| Beta-binomial calculation | 3.685–3.755 | 0.498–0.510 | 7.2–7.5× |
| Complete logistic workflow | 1.130–1.178 | 0.510–0.512 | 2.2–2.3× |
| Complete beta-binomial workflow | 4.396–4.426 | 1.052–1.160 | 3.8–4.2× |

These are two single-process runs of the same synthetic fixture, with the reference executed first. They are not randomized performance trials or human whole-genome capacity demonstrations. The baseline numerical functions are sourced from `1113ec4` while sharing the new installation's unchanged scheduler. See [first run](numerics-benchmark.csv), [second run](numerics-benchmark-repeat.csv), and [reproduction script](benchmark-numerics.R). The script accepts the baseline checkout path, new installed-library path and output CSV path.

Across the 1,000 loci, the maximum absolute logistic p-value difference was `3.77e-11`. All 1,000 compiled beta-binomial fits had status `ok`. The maximum beta-binomial p-value difference was approximately `1.07e-4`, and the maximum absolute log-p difference was `1.09e-4`. Neither raw-p nor BH decisions at 0.05 changed on this fixture. This does not guarantee identical threshold decisions on arbitrary data.

The largest beta-binomial difference was near the null: the old result was approximately 0.9826162, the compiled result 0.9825091. An independent R `nlminb` fit with tighter tolerances and three starts agreed with the compiled result. The input is retained as a regression fixture. Requiring bitwise reproduction of the old optimizer's early stopping would preserve its numerical error.

## Verification and deployment

The installed-package suite passes **355 expectations, with no failures or skips**, including real workers. The local sandbox run passes 349 expectations and skips the six worker expectations because localhost sockets are blocked. Tests compare direct logistic calculations against GLMs, native likelihoods against the original R formula, analytical derivatives against finite differences, and fitted results against R across 5, 20 and 100 samples per group. They cover constant and invalid counts, missing groups, intentionally exhausted iteration limits, batch size equivalence, named outputs and the independent near-null reference. Separate serial/two-worker comparisons pass for Fisher, logistic and beta-binomial methods, including factor identifiers and a case-only chromosome.

`R CMD check --no-manual --ignore-vignettes` completed with **zero errors, two existing warnings and three notes**. Compiled-code checks, installation, loading, examples and tests passed. Warnings concern non-ASCII source strings and the existing print-method signature; notes cover dependency/static-analysis/internal-documentation issues. Vignettes and the PDF manual were not checked. See [check log](numerics-package-check.txt) and [local test results](numerics-test-summary.csv).

Installing this development version from source requires Rcpp and a C++17 compiler. Only macOS arm64 was exercised locally; Linux and Windows compilation remain release-qualification work. Existing database results are preserved until explicitly replaced. Use a new result-table name when comparing old and new fits, and inspect fit status before interpreting changes. General stale-result tracking and whole-genome qualification remain in the broader scalability plan.
