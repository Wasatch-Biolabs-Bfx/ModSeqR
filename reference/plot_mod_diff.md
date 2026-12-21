# Plot Differential Methylation Volcano Raster

Creates a volcano-style raster plot of differential methylation results
using database-backed plotting via \`dbplot\`. This function connects to
a DuckDB database, retrieves the specified differential methylation
table, filters and transforms the data, and generates a raster plot with
\`meth_diff\` on the x-axis and \`-log10(p-value)\` on the y-axis.

## Usage

``` r
plot_mod_diff(mod_db, table_name, fdr_cutoff = 0.05, table = NULL)
```

## Arguments

- mod_db:

  A \`mod_db\` object or a character string representing the file path
  to a DuckDB database. The database must contain a table with
  differential methylation results.

- table_name:

  A character string specifying the name of the table in the database
  containing the differential methylation data. Required columns:
  `meth_diff` and `p_val`.

- fdr_cutoff:

  Numeric. FDR (BH-adjusted p) threshold used to mark genome-wide
  significance on the plot. When the table has a `p_adjust` column, the
  plot adds a dashed line at the raw-p level corresponding to this FDR
  cutoff (the largest `p_val` among windows passing it) and a subtitle
  stating how many windows are significant. This prevents the raw-p
  volcano from implying signal that does not survive multiple-testing
  correction. Default `0.05`.

- table:

  Deprecated. Use `table_name` instead.

## Value

Invisibly returns the `"mod_db"` object (connection closed on return).
The plot is printed to the active graphics device. `last_result` is set
to the `ggplot` object.

## Details

The plot uses \`dbplot::dbplot_raster()\` to efficiently create a raster
visualization of large-scale methylation difference data. It applies a
log10 transformation to the \`p_val\` column and uses a color gradient
to show the density of observations in each bin. A message is printed to
indicate the time taken to generate the plot.

## Examples

``` r
if (FALSE) { # \dontrun{
plot_mod_diff("my_methylation.mod.db", "mod_diff_windows")
} # }
```
