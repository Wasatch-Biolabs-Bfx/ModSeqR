# Package index

## Database Creation

Build and manage methylation databases from .ch3 files

- [`make_mod_archive()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_archive.md)
  : Create a Compressed Methylation Call Archive (.ch3) from a calls
  file.
- [`make_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/make_mod_db.md)
  : Create a Modifications DuckDB from Parquet CH3 files (with optional
  sample naming)
- [`add_mod_samples()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/add_mod_samples.md)
  : Add immutable CH3 files to an external project
- [`convert_mod_storage()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/convert_mod_storage.md)
  : Convert stored calls to durable external Parquet

## Storage, Sources & Projects

Manage external CH3 sources, storage artifacts and portable projects

- [`get_mod_sources()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_sources.md)
  : Inspect or verify external CH3 sources
- [`refresh_mod_sources()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/refresh_mod_sources.md)
  : Accept changed external sources or relink identical moved CH3 files
- [`prune_mod_storage()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/prune_mod_storage.md)
  : Inspect and prune owned recovery and previous-result storage
- [`benchmark_mod_layout()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/benchmark_mod_layout.md)
  : Measure Parquet layout tradeoffs on a specified genomic slice
- [`pack_mod_project()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/pack_mod_project.md)
  : Package a database and its durable dependencies
- [`open_mod_project()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/open_mod_project.md)
  : Open a portable ModSeqR project

## Resources & Run Status

Control memory and workers, and inspect restartable runs

- [`configure_mod_resources()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/configure_mod_resources.md)
  : Configure the shared ModSeqR resource allowance
- [`get_mod_resources()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_resources.md)
  : Inspect shared resource settings and current process memory
- [`get_mod_run_status()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_run_status.md)
  : Inspect analysis recovery and reusable result status
- [`get_mod_window_status()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_window_status.md)
  : Inspect window recovery and output versions

## Connection Management

Open and close persistent connections to an existing database

- [`connect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/connect_mod_db.md)
  : Connect to an existing ModSeqR database
- [`disconnect_mod_db()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/disconnect_mod_db.md)
  : Disconnect from a ModSeqR database

## Summarize Data

Summarize methylation data at different resolutions

- [`summarize_mod_positions()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_positions.md)
  : Summarize per-position methylation calls into a DuckDB table
- [`summarize_mod_regions()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_regions.md)
  : Summarize methylation by annotated regions
- [`summarize_mod_windows()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_windows.md)
  : Summarize modification calls in bounded, restartable windows
- [`summarize_mod_reads()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/summarize_mod_reads.md)
  : Summarize Reads in a Database

## Differential Methylation

Detect and collapse differentially methylated regions

- [`calc_mod_diff()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_diff.md)
  : Calculate Differential Methylation
- [`calc_mod_model()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_model.md)
  : Fit covariate, subject-aware or empirical-Bayes differential models
- [`discover_mod_regions()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/discover_mod_regions.md)
  : Discover CpG-consistent regions and optionally test independent
  samples
- [`collapse_mod_windows()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/collapse_mod_windows.md)
  : Collapse Windows Based on Methylation Differences

## Quality Control & Visualization

QC reports and plotting functions

- [`run_mod_qc()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/run_mod_qc.md)
  : Quality Control Wrapper for Methylation Data
- [`plot_mod_cov()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_cov.md)
  : Calculate and Plot Coverage Statistics
- [`plot_mod_diff()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_diff.md)
  : Plot Differential Methylation Volcano Raster
- [`plot_mod_diff_density()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_diff_density.md)
  : Plot Case vs Control Methylation Fractions as a Density Heatmap
- [`plot_mod_modfrac()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_modfrac.md)
  : Get Methylation Statistics from the Modifications Database
- [`plot_mod_pca()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/plot_mod_pca.md)
  : Perform PCA on Methylation Data
- [`calc_mod_samplecor()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/calc_mod_samplecor.md)
  : Correlation Matrix of Modified Sequence Data

## Database Utilities

Inspect, query, and manage your database

- [`get_mod_dbinfo()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_dbinfo.md)
  : Get Database Statistics
- [`get_mod_tableinfo()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_tableinfo.md)
  : Get Table Information from mod Database
- [`get_mod_cols()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_cols.md)
  : Get Column Names from a DuckDB Table
- [`get_mod_cpg_count()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_cpg_count.md)
  : Count unique CpG sites in a mod database table
- [`get_mod_stats()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_stats.md)
  : Compute Statistics for a Ch3 File
- [`get_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_table.md)
  : Collect Table from DuckDB Database as Tibble
- [`iterate_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/iterate_mod_table.md)
  : Iterate through a projected table without retaining all rows
- [`get_mod_result()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_result.md)
  : Retrieve the Last Computed Result from a mod_db Object
- [`get_mod_tablelist()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/get_mod_tablelist.md)
  : Get Table Names from a mod Database
- [`peek_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/peek_mod_table.md)
  : Preview the First Rows of a Database Table
- [`export_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/export_mod_table.md)
  : Export a table to CSV or Parquet with durable partition recovery
- [`remove_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/remove_mod_table.md)
  : Remove a table from a database connection.
- [`rename_mod_samples()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/rename_mod_samples.md)
  : Rename sample names in a table

## Read-Level Tools

Classify and filter individual reads

- [`classify_mod_reads()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/classify_mod_reads.md)
  : Classify Reads as Case or Control Based on Methylation Profiles
- [`trim_mod_reads()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/trim_mod_reads.md)
  : Trim methylation calls at the read ends in a mod database
- [`filter_mod_table()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/filter_mod_table.md)
  : Filter a DuckDB Table and Save to a New Table

## Advanced Queries

Run custom SQL or dplyr queries on your database

- [`run_mod_sql()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/run_mod_sql.md)
  : Execute a query on a mod Database
- [`run_mod_dplyr()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/run_mod_dplyr.md)
  : Execute an Expression on a DuckDB Table with Optional
  Materialization

## Pipeline

Run a full analysis in one command

- [`run_mod_analysis()`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/run_mod_analysis.md)
  : Run Differential Analysis on Methylation Data

## Package

Package-level documentation and internal classes

- [`ModSeqR-package`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/ModSeqR.md)
  [`ModSeqR`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/ModSeqR.md)
  : ModSeqR: Methylation Data Analysis from Nanopore Sequencing
- [`print(`*`<mod_db>`*`)`](https://wasatch-biolabs-bfx.github.io/ModSeqR/reference/print.mod_db.md)
  : Print a mod_db Object
