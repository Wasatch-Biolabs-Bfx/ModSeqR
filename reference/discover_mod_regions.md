# Discover CpG-consistent regions and optionally test independent samples

Discover CpG-consistent regions and optionally test independent samples

## Usage

``` r
discover_mod_regions(
  mod_db,
  discovery_cases,
  discovery_controls,
  test_cases = NULL,
  test_controls = NULL,
  input_table = "calls",
  output_table = "adaptive_regions",
  window_size = 1000,
  step_size = 250,
  min_diff = 0.2,
  boundary_diff = 0.1,
  min_samples = 2,
  min_sites = 3,
  max_gap = 1000,
  mod_type = "mh",
  mod_code = c("m", "h", "m + h"),
  calc_type = "beta_bin",
  resume = TRUE
)
```

## Arguments

- mod_db:

  A mod_db object.

- discovery_cases, discovery_controls:

  Explicit biological samples used only for discovery.

- test_cases, test_controls:

  Optional independent samples for final inference. Both groups must be
  supplied together and disjoint from discovery samples.

- input_table:

  Raw calls or unique position counts.

- output_table:

  Named region-boundary output. Intermediate names use this prefix.

- window_size, step_size:

  Coarse discovery window width and step in bases.

- min_diff:

  Minimum absolute coarse mean-fraction difference.

- boundary_diff:

  Minimum absolute individual-CpG mean-fraction difference.

- min_samples:

  Covered samples required per group at each discovery unit.

- min_sites:

  Minimum CpGs in a final consistent stretch.

- max_gap:

  Maximum bases between consecutive informative CpGs in one stretch.

- mod_type:

  Modification count label, default mh.

- mod_code:

  Modification codes used when summarizing raw calls.

- calc_type:

  Final independent region-test method, default beta_bin.

- resume:

  Resume matching interrupted work.

## Value

Invisibly mod_db; last_result names boundaries, evidence, summaries and
tests.

## Details

Coarse effect screening selects candidate spans. Per-CpG discovery
effects refine edges and split opposite or insufficient effects inside a
span. Final boundaries enclose observed CpG anchors; bases between
observed anchors remain unresolved. Density is not used. No discovery
p-value is reported as region significance. Final tests re-summarize
unique inside-region positions from explicitly independent samples and
correct across final regions. Sample-name disjointness cannot establish
biological independence: do not split technical replicates or repeated
measurements of the same subject across sets.
