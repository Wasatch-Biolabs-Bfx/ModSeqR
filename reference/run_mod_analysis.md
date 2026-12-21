# Run Differential Analysis on Methylation Data

This function performs a differential analysis on methylation data based
on the specified input table and applies the appropriate summarization
method. It supports analysis of positions, regions, or windows. The
function handles the summarization of methylation data and performs
differential modification analysis based on case-control comparisons.

## Usage

``` r
run_mod_analysis(
  mod_db,
  out_path = NULL,
  input_table,
  region_file = NULL,
  window_size = 1000,
  step_size = 10,
  cases,
  controls,
  mod_type = "mh",
  calc_type = "fast_fisher",
  p_val_max = 0.05,
  call_type = NULL,
  output_table = NULL,
  export_all = FALSE
)
```

## Arguments

- mod_db:

  A \`mod_db\` object representing the DuckDB database containing
  methylation data. The database should include necessary tables for the
  analysis, such as positions, regions, or windows.

- out_path:

  The directory in which the "Mod_Diff_Analysis_Results" directory
  containing result data will be written out too. If the user does not
  provide a directory, the working directory will be used.

- input_table:

  A character string specifying the name of the table to analyze, or one
  of the default types: `"positions"`, `"regions"`, or `"windows"`. If
  the table already exists in the database, summarization is skipped and
  its type is detected automatically. If it does not exist and the value
  is a known default type, the appropriate summarization function is run
  first.

- region_file:

  A character string specifying the path to the region annotation file
  (required if \`input_table\` is \`"regions"\`). This file should be in
  a supported format (e.g., BED, CSV, TSV).

- window_size:

  An integer specifying the window size for summarizing methylation data
  if \`input_table\` is \`"windows"\`. The default value is 1000.

- step_size:

  An integer specifying the step size for sliding windows if
  \`input_table\` is \`"windows"\`. The default value is 10.

- cases:

  A character vector of sample names to be used as cases in the
  differential analysis. This argument is required and cannot be NULL.

- controls:

  A character vector of sample names to be used as controls in the
  differential analysis. This argument is required and cannot be NULL.

- mod_type:

  A character string specifying the modification type to analyze. The
  default is \`"mh"\`, which includes both methylation and
  hydroxymethylation. Other options are \`"c"\` for unmodified cytosine,
  \`"m"\` for methylation, and \`"h"\` for hydroxymethylation.

- calc_type:

  A character string specifying the type of statistical test to use for
  the differential analysis. The default is \`"fast_fisher"\`, but other
  calculation methods can be implemented.

- p_val_max:

  Adjusted p-value (FDR) cutoff for significant exports.

- call_type:

  Deprecated. Use `input_table` instead.

- output_table:

  Optional differential result name.

- export_all:

  Export all per-sample observations to CSV, default FALSE.

## Value

Invisibly returns the `"mod_db"` object (connection closed on return).
`last_result` is set to a named character vector of exported file paths:
`mod_diff` (full differential results), `all_cpgs` (all CpG data), and
`sig_cpgs` (significant sites only).

## Details

This function first checks whether the specified `input_table` already
exists in the database. If it does, summarization is skipped and the
table type is auto-detected from its columns. If it does not exist and
`input_table` is one of `"positions"`, `"regions"`, or `"windows"`, the
appropriate `summarize_mod_*()` function is called first. It then
proceeds with a differential modification analysis between the provided
case and control samples.
