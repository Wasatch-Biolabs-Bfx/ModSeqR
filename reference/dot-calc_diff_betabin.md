# Beta-Binomial Differential Modification Test

Internal function called by
[`calc_mod_diff()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md)
when `calc_type = "beta_bin"`. Implements a beta-binomial model that
accounts for biological variability (overdispersion) across replicates.
Both groups share a dispersion parameter. The asymptotic
likelihood-ratio test does not guarantee calibration with few
replicates, unequal group dispersions, or coverage related to
modification. Inspect fit status and validate the model for the
experimental design.

## Usage

``` r
.calc_diff_betabin(in_dat, group_vars)
```

## Arguments

- in_dat:

  A lazy `tbl` (DuckDB-backed) with columns: `sample_name`, grouping
  columns (e.g. `chrom`, `start`, `end`, `region_name`), `num_calls`,
  `mod_counts`, and `exp_group` (`"case"` or `"control"`).

- group_vars:

  Columns identifying one locus.

## Value

A data.frame with one row per locus containing:

- grouping columns:

  e.g. chrom, start, end, region_name

- num_samples_case / num_samples_control:

  sample counts per group

- num_calls_case / num_calls_control:

  total reads per group

- mod_counts_case / mod_counts_control:

  total modified reads per group

- mod_frac_case / mod_frac_control:

  mean per-sample mod fraction

- meth_diff:

  difference between fitted case and control means

- overdispersion:

  estimated phi

- p_val:

  likelihood-ratio test p-value

Additional columns report lrt_stat, fit_status, null_convergence and
alt_convergence. Failed fits have missing p-values. Constant loci have
p=1 and undefined dispersion.

## Details

The beta-binomial log-likelihood for a single observation is: \$\$\log
P(x \| n, \mu, \phi) = \log\binom{n}{x} + \sum\_{j=0}^{x-1}
\log(\mu(1-\phi)/\phi + j) + \sum\_{j=0}^{n-x-1}
\log((1-\mu)(1-\phi)/\phi + j) - \sum\_{j=0}^{n-1} \log((1-\phi)/\phi +
j)\$\$

When \\\phi \to 0\\, the beta-binomial reduces to a standard binomial.
Optimisation uses `stats::optim(method = "L-BFGS-B")` with logit/log
transforms for numerical stability.

A compiled C++ batch routine uses R math functions and R's L-BFGS-B
optimizer. Analytical gradients and cached likelihood constants avoid
repeated R callbacks.

## Model

At each genomic locus, each sample's modified-read count is modelled as:
\$\$X_i \sim \mathrm{BetaBinomial}(n_i,\\ \alpha,\\ \beta)\$\$ where
\\n_i\\ is the total read count for sample \\i\\, and \\\alpha, \beta\\
are the beta distribution shape parameters shared across samples within
a group.

We reparameterise to \\\mu = \alpha / (\alpha + \beta)\\ (mean
modification fraction) and \\\phi = 1 / (\alpha + \beta + 1)\\
(overdispersion, 0-1).

A likelihood-ratio test compares:

- **H0 (null):** one shared \\\mu\\ for both groups

- **H1 (alt):** separate \\\mu\_{case}\\ and \\\mu\_{control}\\

Both models share a single overdispersion parameter \\\phi\\. The test
statistic \\-2 \log(\Lambda)\\ is compared to a \\\chi^2_1\\
distribution to obtain a p-value.
