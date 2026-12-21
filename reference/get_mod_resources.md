# Inspect shared resource settings and current process memory

Inspect shared resource settings and current process memory

## Usage

``` r
get_mod_resources()
```

## Value

A list with configuration, current aggregate RSS (including registered
parallel workers on Unix), live engine settings, the native QC matrix
backend, and the most recently calculated batch plan for each operation.
