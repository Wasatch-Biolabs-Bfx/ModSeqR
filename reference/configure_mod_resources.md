# Configure the shared ModSeqR resource allowance

Configure the shared ModSeqR resource allowance

## Usage

``` r
configure_mod_resources(
  total_memory = NULL,
  engine_fraction = 2/3,
  r_mb = NULL,
  block_bp = 1e+07,
  spill_limit = "100GB"
)
```

## Arguments

- total_memory:

  Total allowance for this R process and its workers, e.g. "18GB".

- engine_fraction:

  Fraction reserved collectively for open DuckDB engines.

- r_mb:

  Planning allowance in MB for numerical/collection work, including
  temporary copies. NULL uses half the non-engine allowance, capped at 1
  GB.

- block_bp:

  Maximum genomic span per preparation block.

- spill_limit:

  Per-engine scratch-file quota, e.g. "100GB".

## Value

The effective configuration invisibly.

## Details

Admission budgets span connections in this R session. Runtime RSS checks
run at batch boundaries and include child processes; this is not an OS
hard limit. Independent R sessions need scheduler/container limits for
system-wide enforcement.
