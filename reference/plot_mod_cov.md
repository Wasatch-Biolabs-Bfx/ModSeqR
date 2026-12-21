# Calculate and Plot Coverage Statistics

This function calculates and optionally plots statistics for coverage
data from methylation sequencing experiments. It can handle both
positional and regional methylation data.

## Usage

``` r
plot_mod_cov(
  mod_db,
  input_table = "positions",
  plot = TRUE,
  save_path = NULL,
  max_rows = NULL,
  call_type = NULL,
  cache = TRUE,
  cache_version = NULL,
  scale = c("log10", "linear", "sqrt"),
  count_scale = c("linear", "log10")
)
```

## Arguments

- mod_db:

  A data base either linking to the file name or of class mod_db.

- input_table:

  A string specifying the table name to analyze coverage on. Default is
  `"positions"`.

- plot:

  Logical, if `TRUE`, the function will generate a histogram of the
  coverage data. Default is `TRUE`.

- save_path:

  Pathway to save the plot to. Usually .pdf or .png.

- max_rows:

  The maximum amount of rows wanted for calculation. This argument can
  help analysis run faster when there is a lot of data.

- call_type:

  Deprecated. Use `input_table` instead.

- cache:

  Persist and reuse full-data distribution summaries, default TRUE.
  Random max_rows samples are never cached. FALSE recomputes without
  caching.

- cache_version:

  Optional immutable input version string. NULL (default) validates the
  measured column with a content scan before reuse. Supplying a version
  skips that scan; the caller must change it whenever input values
  change.

- scale:

  Scale on which coverage is binned and drawn: `"log10"` (default; most
  positions have a few reads and a few have thousands, so this shows
  both), `"linear"`, or `"sqrt"` (spreads out the low end less
  aggressively than log10). The axis is labeled in reads whatever the
  scale. Positions with zero coverage cannot be shown on the log10 scale
  and are reported in a message.

- count_scale:

  Scale of the observation-count axis: `"linear"` (default) or
  `"log10"`, which makes the sparsely populated high-coverage tail
  visible.

## Value

Invisibly returns the `"mod_db"` object (connection remains reusable).
Prints summary statistics when `plot = FALSE`, or a histogram when
`plot = TRUE`. `last_result` is set to the `ggplot` object when
`plot = TRUE`.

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

# Get coverage statistics for the 'positions' input table without plotting
plot_mod_cov(mod_db = mod_db, input_table = "positions", plot = FALSE)
disconnect_mod_db(mod_db)
} # }
```
