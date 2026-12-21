# Get Methylation Statistics from the Modifications Database

This function retrieves and calculates methylation statistics (mean
methylation fractions) from a specified table in the mod database. It
can either return summary statistics or plot a histogram of the
methylation values, depending on the user's preference.

## Usage

``` r
plot_mod_modfrac(
  mod_db,
  input_table = "positions",
  plot = TRUE,
  save_path = NULL,
  max_rows = NULL,
  call_type = NULL,
  value = NULL,
  cache = TRUE,
  cache_version = NULL
)
```

## Arguments

- mod_db:

  A string. The path to the database containing mod files from nanopore
  data.

- input_table:

  A string specifying the table name to retrieve data from. Default is
  `"positions"`.

- plot:

  A logical value. If TRUE, a histogram of methylation values is
  plotted. Default is TRUE.

- save_path:

  Pathway to save the plot to. Usually .pdf or .png.

- max_rows:

  The maximum amount of rows wanted for calculation. This argument can
  help analysis run faster when there is a lot of data.

- call_type:

  Deprecated. Use `input_table` instead.

- value:

  Optional fraction-column name as a string; defaults to mh_frac when
  available, otherwise m_frac. Reported distributions are percentages.

- cache:

  Persist and reuse full-data distribution summaries, default TRUE.
  Random max_rows samples are never cached. FALSE recomputes without
  caching.

- cache_version:

  Optional immutable input version string. NULL (default) validates the
  measured column with a content scan before reuse. Supplying a version
  skips that scan; the caller must change it whenever input values
  change.

## Value

Invisibly returns the `"mod_db"` object (connection remains reusable).
Prints summary statistics when `plot = FALSE`, or a histogram when
`plot = TRUE`. `last_result` is set to the `ggplot` object when
`plot = TRUE`.

## Details

The function connects to the specified database, checks for the
existence of the relevant table, and retrieves methylation fraction
data. If the table contains methylation data, it prioritizes the
\`mh_frac\` column over others. Depending on the input table type, it
can compute statistics for either per base, per window, or per region.
If \`plot\` is set to TRUE, it generates a histogram of the methylation
values.

## Note

Missing and nonfinite fractions are omitted from distribution summaries.

## Bounded distributions

Counts, moments and histogram bins are aggregated in DuckDB. Quantiles
are approximate. With plot=FALSE, last_result contains summary,
quantiles and bins; with plot=TRUE, these are attached to the plot as
its statistics attribute.

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires an existing database with a positions table.
mod_db <- connect_mod_db("my_data.mod.db")

# Get methylation statistics for the 'positions' input table without plotting
plot_mod_modfrac(mod_db = mod_db, input_table = "positions", plot = FALSE)
disconnect_mod_db(mod_db)
} # }
```
