# Retrieve the Last Computed Result from a mod_db Object

Returns the result object stored by the most recent pipe-compatible
function (e.g., the correlation matrix from
[`calc_mod_samplecor()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_samplecor.md),
or the PCA list from
[`plot_mod_pca()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_pca.md)).
Returns `NULL` if no result has been stored yet.

## Usage

``` r
get_mod_result(mod_db)
```

## Arguments

- mod_db:

  A `"mod_db"` object.

## Value

The stored result object, or `NULL`. The type depends on which function
populated it:

- [`calc_mod_samplecor()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_samplecor.md)
  — a numeric correlation `matrix`

- [`plot_mod_pca()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_pca.md)
  — a named `list` with elements `pca` (`prcomp` object) and `scores`
  (data frame of PC scores)

- [`calc_mod_diff()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md)
  — a data frame preview of the result table

## Examples

``` r
if (FALSE) { # \dontrun{
mod_db <- calc_mod_samplecor(mod_db)
cor_matrix <- get_mod_result(mod_db)

mod_db <- plot_mod_pca(mod_db)
pca_scores <- get_mod_result(mod_db)$scores
} # }
```
