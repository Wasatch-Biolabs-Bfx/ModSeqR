# ModSeqR

![](reference/figures/WBL_MODSEQR.png)

## Version 1.3.6

This release contains the scalability foundation: restartable SQL
windows, bounded statistical batches, and corrected 0-based half-open
summary coordinates. It also includes [external CH3 storage, reusable
summaries, statistical recovery and bounded
QC](https://wasatch-biolabs-bfx.github.io/ModSeqR/review/scalability/STORAGE_RECOVERY_QC.md).
New databases default to external storage; keep their source CH3 files
available. Read the [migration
notes](https://wasatch-biolabs-bfx.github.io/ModSeqR/review/scalability/MIGRATION.md)
before reusing an existing analysis. The [six-area scalability
guide](https://wasatch-biolabs-bfx.github.io/ModSeqR/review/scalability/SIX_AREA_IMPLEMENTATION.md)
explains shared resource controls, portable projects, per-sample caches,
adaptive region discovery, inside-region fragment voting,
covariate/subject models, empirical Bayes and exact all-locus QC.
Collection returns every row and stops with an error if a result is too
large for R; use lazy access or iteration for those. Whole-genome cohort
qualification still requires real data.

**Publication:** If you use ModSeqR in your research, please cite our
paper in *BMC Genomics*:  
[ModSeqR: An R package for managing direct whole methylome sequencing
data](https://link.springer.com/article/10.1186/s12864-026-12655-5)

**ModSeqR** is an R package managing Direct Whole Methylome Sequencing
(dWMS) data. It creates a database, and processes it with unique
options. Data can be summarized by positions, windows, or provided an
annotation bed file, by unique genomic regions. The package also offers
quality control functions, differential methylation, and a sliding
window analysis.

The website at
[wasatch-biolabs-bfx.github.io/ModSeqR/](https://wasatch-biolabs-bfx.github.io/ModSeqR/)
provides the official documentation and usage guide for the tool.

## Installation

The development branch includes compiled statistical routines.
Installing it from source requires Rcpp and a C++17 compiler (Rtools on
Windows, Xcode Command Line Tools on macOS, or a suitable compiler on
Linux).

For easy visualization and data management, we encourage you to download
and use RStudio. RStudio download instructions can be found
[here](https://posit.co/download/rstudio-desktop/).

``` r

# Install ModSeqR from GitHub (pick one, install the package first if needed)
install.packages("remotes")
remotes::install_github("Wasatch-Biolabs-Bfx/ModSeqR", build_vignettes = FALSE)

# or
install.packages("devtools")
devtools::install_github("Wasatch-Biolabs-Bfx/ModSeqR", build_vignettes = FALSE)

# Access Package
library(ModSeqR)
```

***For Linux Users:*** *System packages may need to be intalled in order
to use devtools. Instructions can be found online. An example guide for
this can be found
[here](https://www.digitalocean.com/community/tutorials/how-to-install-r-packages-using-devtools-on-ubuntu-16-04).*

## Creating .ch3 Files

If your sequencing data is coming from [Wasatch
Biolabs](https://www.wasatchbiolabs.com/), `.ch3` files can be delivered
directly with your batch upon request. These files contain methylation
calls from a third-generation sequencing run. Typically, one .ch3 file
is created per sample, and each file compresses large amounts of raw
data into a usable intermediate format.

If .ch3 files were not provided, you can build them yourself using the
`make_ch3_archive()` function in this package. This takes a
tab-delimited file of methylation calls (such as the output of
`modkit extract-calls`) and compresses it into .ch3 format for
downstream use.

``` r

# Convert a calls.tsv file to compressed .ch3 format
make_mod_archive(
  file_name   = "calls.tsv",   # input modkit calls file
  sample_name = "sample1",     # will be embedded in output filenames
  out_path    = "output_dir/", # where to write .ch3 files
  short_ids   = TRUE           # optionally shorten read_id to reduce size
)
```

### Important:

- .ch3 files use 0-based, half-open genome coordinates (like BED files).
- Example: a CpG at base 1000 (1-based) will appear as start=999,
  end=1001.
- Each output archive is written in compressed Parquet format (zstd),
  typically producing multiple .ch3 files per sample (e.g.,
  sample1-0.ch3, sample1-1.ch3).

## Example Data

If you’d like to test the package without generating your own .ch3
files, small example data are included with the package in:

`ModSeqR/inst/extdata/ch3_files/`

You can download these example .ch3 files directly from the GitHub
repository under the inst/extdata/ch3_files folder.

These test files can be used to practice building a database and running
the full analysis workflow.

``` r

# Example: build a test database using included example files
example_path <- system.file("extdata/ch3_files", package = "ModSeqR")
mod_db <- make_mod_db(example_path, db_name = "example_db")
```

## Instructions

Begin with .ch3 files created by Wasatch Biolabs or individually, and
build a database using
[`make_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_db.md).
This will at first hold a calls table. If you would like to see key
stats on your CH3 file, call
[`get_mod_stats()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_stats.md).
This shows information like CpG coverage, calls by flag value, high
confidence calls, high quality calls, and average read length.

### Summarize Data

After a database is created, a user can summarize their data by position
([`summarize_mod_positions()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_positions.md)),
by regions
([`summarize_mod_regions()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_regions.md)),
by windows
([`summarize_mod_windows()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_windows.md)),
or by reads
(([`summarize_mod_reads()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_reads.md)).

### Differential Methylation

A differential methylation analysis can be conducted on positional,
regional, or window data using
[`calc_mod_diff()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md).
The function automatically selects a statistical test based on your
sample sizes — Wilcoxon rank-sum for 5+ replicates per group, or
Fisher’s exact test otherwise — or you can set `calc_type` manually.
Available options are `"wilcox"`, `"fast_fisher"`, `"r_fisher"`,
`"log_reg"`, and `"beta_bin"`. Use `mod_type` to specify which
modification to test (e.g., `"mh"` for 5mC/5hmC, `"a"` for m6A), and
`min_sites` to filter out windows with poor modification call coverage.
After calculating methylation differences between windows, use
[`collapse_mod_windows()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/collapse_mod_windows.md)
to collapse significant windows in a methylation dataset. This merges
contiguous regions that meet the specified criteria.

Pooled Fisher and simple logistic tests do not model donor-level
overdispersion. The beta-binomial test models replicate variation but
currently assumes a shared dispersion across groups; inspect
`fit_status` and assess the model assumptions for the experimental
design. See the [dense-cohort and calibration
report](https://wasatch-biolabs-bfx.github.io/ModSeqR/review/scalability/DENSE_COHORT_CALIBRATION.md)
for measured performance and simulation results.

**Memory note:** SQL tests write directly to DuckDB; R-backed tests use
complete-locus batches controlled by `loci_per_batch`. Parallel workers
return file paths and share the engine allowance. Database staging and
global correction can spill; R allocations still require memory
headroom. See the [migration
notes](https://wasatch-biolabs-bfx.github.io/ModSeqR/review/scalability/MIGRATION.md).

### Get Database Stats

If you would like to see key stats on your database at any time,
including what unique sample names are in the data for a differential
analysis, call
[`get_mod_dbinfo()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_dbinfo.md).
To see what columns are in a table in your database and how many records
(rows) there are, call
[`get_mod_tableinfo()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_tableinfo.md)
with your database and desired table name.

### Quality Control

[`run_mod_qc()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/run_mod_qc.md)
can be called to visually assess any data. Running a QC can take a long
time on large data, so set the argument `max_rows` to a reasonable value
(ex. 1000) to assess data faster. To view and extract a table, call
`export_table()` to export any data table from the database to a file,
or use `get_table()` to import as a tibble into your local environment.
Similarily, use `max_calls` if you are fine with a smaller, randomized
set of data.

If you would like to run everything in one command, call
[`run_mod_analysis()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/run_mod_analysis.md).

## Paradigm

You can pipe your functions together, or feel free to call each function
one line at a time. Below are two examples of this.

``` r

setwd("/home/directory/analysis")

# Build database and run analysis in a pipe
mod_db <- make_mod_db(
  ch3_files = "../ch3_files_directory",
  db_name   = "my_data") |>
  summarize_mod_windows() |>
  calc_mod_diff(input_table = "windows",
                cases    = c("sperm"),
                controls = c("blood")) |>
  collapse_mod_windows()

# Retrieve the last computed result without breaking the pipe
collapsed <- get_mod_result(mod_db)

# Connect to an existing database (e.g. in a new R session)
mod_db <- connect_mod_db("my_data.mod.db")

# Optionally specify resource limits at connect time
mod_db <- connect_mod_db("my_data.mod.db",
                          memory_limit = "32GB",
                          threads      = 8)

# Build and analyze through separate lines
mod_db <- make_mod_db(ch3_files = "../ch3_files_directory", db_name = "my_data")
mod_db <- summarize_mod_windows(mod_db)
mod_db <- calc_mod_diff(mod_db, input_table = "windows", cases = c("sperm"), controls = c("blood"))
mod_db <- collapse_mod_windows(mod_db)

# Run entire differential methylation analysis in one function
run_mod_analysis(mod_db, 
             out_path = "/analysis",
             call_type = "windows",
             cases = c("sperm"),
             controls = c("blood"))

# Check to see what's in your database at any time
get_mod_dbinfo(mod_db)

# Check to see the columns in any table 
get_mod_tableinfo(mod_db, "windows")

# Export differentially methylated data to your computer
export_mod_table(mod_db, "collapsed_windows", "../results_directory")

# OR, to work with your data locally in your R environment
positions <- get_mod_table(mod_db, "positions")
windows <- get_mod_table(mod_db, "windows")
regions <- get_mod_table(mod_db, "regions")

#DONE! Data has been analyzed and exported!
```

### Convenience Functions

ModSeqR also provides a few helper utilities to make it easier to
inspect and manage your database:

``` r

# Connect to an existing database (e.g. in a new R session)
mod_db <- connect_mod_db("my_data.mod.db")

# Disconnect explicitly when done (or let GC close it automatically)
disconnect_mod_db(mod_db)

# View all column names in a given table
get_mod_cols(mod_db, "calls")

# Count unique CpG sites (based on start/end)
get_mod_cpg_count(mod_db, table_name = "calls")

# Show high-level database statistics (size, tables, sample names)
get_mod_dbinfo(mod_db)

# Get detailed information about a specific table
get_mod_tableinfo(mod_db, "positions")

# List all tables currently in the database
get_mod_tablelist(mod_db)

# Preview a table without leaving the pipeline
peek_mod_table(mod_db, "windows")

# Retrieve the result stored by the most recent pipeline function
get_mod_result(mod_db)

# Rename sample names inside any table
rename_mod_samples(mod_db, "positions",
                   samples_map = c("old_name" = "new_name"))

# Remove a table from the database
remove_mod_table(mod_db, "temp_table")
```

## Getting Help

To see detailed documentation on a specific function in R, call
`?{function}`. Example:

``` r

?make_mod_db()
```

This will render development documentation for that function in the Help
tab in Rstudio

### Vignette

To get detailed instructions and help working through the package,
download and view our vignette in this github repo at
`docs/ModSeqRWalkthrough.html`.

Or, build and follow along the vignette by calling:

``` r

browseVignettes("ModSeqR")
```

in R and click on HTML in your browser. Or, to browse the vignette in
your R environment, call

``` r

vignette("ModSeqRWalkthrough")
```

## License

This package is distributed under the **Personal and Internal Research
License (v1.1)**, based on the [PolyForm Noncommercial License
1.0.0](https://polyformproject.org/licenses/noncommercial/1.0.0), with
an additional grant of rights for internal research use provided by
Wasatch Biolabs.

- ✅ Free for personal use, academic research, educational, and other
  noncommercial purposes.  
- ✅ Commercial organizations may also use it internally for research
  and evaluation.  
- ❌ Not permitted for commercial services, fee-for-service analysis,
  redistribution, or production use.

See the full license text in the
[LICENSE](https://wasatch-biolabs-bfx.github.io/ModSeqR/LICENSE) file
included with this repository.

If you have any suggestions or requested features, please email Jonathon
Hill at <jhill@byu.edu>.

If you use ModSeqR in your research, please cite:

Zimmerman, H.E., Moore, J.L., Miller, R.H. et al. ModSeqR: an R package
for efficient analysis of modified nucleotide data. *BMC Genomics* 27,
318 (2026). <https://doi.org/10.1186/s12864-026-12655-5>

#### Developed by Hailey Zimmerman & Dr. Jonathon Hill at Wasatch Biolabs.

#### Visit us on [our website](https://www.wasatchbiolabs.com/) for more details.

![](reference/figures/wbl_main_logo.png)
