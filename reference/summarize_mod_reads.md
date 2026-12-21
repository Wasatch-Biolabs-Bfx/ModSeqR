# Summarize Reads in a Database

This function summarizes reads from a database, filtering and processing
the data based on a provided key table (if given). It computes
statistics on the reads such as the number of calls, CpG positions, and
fractions of methylation (\`m\`), hydroxymethylation (\`h\`), and total
calls. The function interacts with the database to generate a \`reads\`
table.

## Usage

``` r
summarize_mod_reads(
  mod_db,
  input_table = "calls",
  output_table = "reads",
  regions_table = NULL,
  min_length = 100,
  min_CGs = 5,
  input_calls_table = NULL,
  output_reads_table = NULL,
  resume = TRUE,
  reuse = TRUE,
  overwrite = TRUE,
  read_buckets = NULL
)
```

## Arguments

- mod_db:

  A character string specifying the path to the DuckDB database.

- input_table:

  A string specifying the name of the input calls-format table to
  summarize. Accepts any table with the required columns. Default is
  `"calls"`. Required columns: `read_id`, `sample_name`, `chrom`,
  `start`, `end`, `read_length`, `call_code`.

- output_table:

  A string specifying what the output table should be called in the
  database. Default is `"reads"`.

- regions_table:

  Optional database annotation table name or path to a CSV, TSV, or BED
  file specifying genomic regions to filter reads by. Must include
  columns: `chrom`, `start`, `end`.

- min_length:

  An integer specifying the the minimum read_length.

- min_CGs:

  An integer specifying the minimum number of CG sites required for a
  read to be included in the summary.

- input_calls_table:

  Deprecated. Use `input_table` instead.

- output_reads_table:

  Deprecated. Use `output_table` instead.

- resume, reuse, overwrite:

  Resume read partitions, reuse validated outputs, or replace after
  success.

- read_buckets:

  Optional read-hash bucket count per sample; NULL plans automatically.

## Value

Invisibly returns the `"mod_db"` object with `current_table` set to
`output_table`. `last_result` is set to a tibble with columns
`sample_name` and `n` (row count per sample).

## Details

A reusable Parquet layout groups complete sample/read identities into
hash partitions. Each output partition and completion marker commit
together. Optional half-open annotation membership is a semi-join, so
overlapping regions do not duplicate call rows. num_sites counts unique
chromosome/start anchors, while total_calls counts observations.

One output row is one alignment block, keyed by `sample_name`,
`read_id`, `chrom` and, when the input has it, `flag`. A chimeric read's
primary and supplementary alignments (or opposite-strand blocks on one
chromosome) are summarized separately rather than averaged across
unrelated loci. `alignment_chromosomes` still reports how many
chromosomes the whole read touched, so multichromosome reads stay
identifiable.

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires an existing database and annotation file.
mod_db <- connect_mod_db("my_data.mod.db")
region_bed <- "islands_hg38.bed"

# Summarize Reads
summarize_mod_reads(mod_db, regions_table = region_bed)
disconnect_mod_db(mod_db)
} # }
```
