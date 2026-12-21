# Print a mod_db Object

S3 print method for objects of class `"mod_db"`. Displays the database
file path, the current active table, the connection status, and — if a
result has been stored — the class and dimensions of `last_result`.

## Usage

``` r
# S3 method for class 'mod_db'
print(mod_db)
```

## Arguments

- mod_db:

  An object of class `"mod_db"`.

## Value

Called for its side effects (printing). Invisibly returns `mod_db`.

## Details

Output example:


    <mod_db object>
    Database file:
      my_data.mod.db
    Current table:
      mod_diff_windows
    Connection:
      persistent (open)
    Last result: <matrix> [6 x 6]

`last_result` is set by functions that compute an in-memory result
(`calc_mod_samplecor`, `plot_mod_pca`, `calc_mod_diff`). Retrieve it
with `get_mod_result(mod_db)` or `mod_db$last_result`.

## Examples

``` r
if (FALSE) { # \dontrun{
mod_db <- calc_mod_samplecor(mod_db)
print(mod_db)   # shows Last result: <matrix> [N x N]
} # }
```
