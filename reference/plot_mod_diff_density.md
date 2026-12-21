# Plot Case vs Control Methylation Fractions as a Density Heatmap

Generates a 2-D density heatmap of \`mh_frac_case\` vs
\`mh_frac_control\` methylation fractions from a
differential-methylation table in a DuckDB database. Density is a
SQL-aggregated 2-D histogram rendered as a raster layer. Optional
threshold lines can be drawn above and below the identity line.

## Usage

``` r
plot_mod_diff_density(
  mod_db,
  table_name,
  thresh = c(0.2, 0.3),
  palette = "turbo",
  n_kde = 250,
  table = NULL
)
```

## Arguments

- mod_db:

  A path to the modification DuckDB database, or an open database
  connection object.

- table_name:

  A string specifying the table name within the database. Required
  columns: `mh_frac_case` and `mh_frac_control`.

- thresh:

  A numeric vector of length 1 or 2 giving offset distances from the
  identity line at which to draw dashed red threshold lines (default
  `c(0.2, 0.3)`). For each value `t`, lines are drawn at `y = x + t` and
  `y = x - t`. If `NULL`, no threshold lines are drawn.

- palette:

  A string specifying the viridis color palette for density shading
  (default `"turbo"`). Other options include `"viridis"`, `"plasma"`,
  `"cividis"`, etc.

- n_kde:

  Integer. Histogram grid resolution (legacy name), default 250,
  maximum 500. At most n_kde squared cells are transferred to R.

- table:

  Deprecated. Use `table_name` instead.

## Value

Invisibly returns the `"mod_db"` object (connection closed on return).
The plot is printed to the current graphics device. `last_result` is set
to the `ggplot` object.

## Details

The function bins paired fractions in SQL on the unit square `[0,1]²`,
normalizes bin counts to density, and renders the surface using
`geom_raster`. A solid black identity line (`y = x`) is overlaid for
reference. If `thresh` is non-`NULL`, dashed red lines are added at
`y = x ± t` for each value `t` in `thresh`. Both axes are constrained to
`[0, 1]`.

## Examples

``` r
if (FALSE) { # \dontrun{
plot_mod_diff_density("my_data/my.mod.db", table_name = "chr5", thresh = c(0.25, 0.35))
} # }
```
