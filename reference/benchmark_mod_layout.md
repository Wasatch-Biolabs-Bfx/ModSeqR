# Measure Parquet layout tradeoffs on a specified genomic slice

Measure Parquet layout tradeoffs on a specified genomic slice

## Usage

``` r
benchmark_mod_layout(
  mod_db,
  sample,
  chrom,
  start,
  end,
  row_group_sizes = c(8192, 32768, 131072),
  queries = 10,
  input_table = "calls"
)
```

## Arguments

- mod_db:

  A mod_db object.

- sample, chrom:

  Sample and chromosome to probe.

- start, end:

  Half-open genomic slice for the layout comparison.

- row_group_sizes:

  Row-group targets to compare.

- queries:

  Number of evenly spaced selective interval queries per variant.

- input_table:

  Source calls or positions.

## Value

Data frame of measured layout sizes, times and count validation.

## Details

Writes chromosome/start-sorted Parquet variants on disk beside the
database, verifies interval counts, and measures elapsed write/query
time and file size. The operating-system cache is not flushed, so query
times are warm cache probes, not guaranteed cold-storage throughput.
Probe files are removed.
