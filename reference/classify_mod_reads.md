# Classify Reads as Case or Control Based on Methylation Profiles

Uses CpGs inside reference regions to classify complete sample/read
identities as case, control or unknown. Region evidence is retained and
overlapping-region CpG votes are deduplicated before the combined
fragment label is assigned.

## Usage

``` r
classify_mod_reads(
  mod_db,
  input_table = "calls",
  output_table = "classified_reads",
  key_table,
  case = "case",
  control = "control",
  meth_diff_threshold = 0.1,
  reads_table = NULL,
  table_name = NULL,
  min_cpgs = 1,
  min_votes = 1,
  vote_fraction = 0.6,
  conflict = c("unknown", "majority"),
  resume = TRUE,
  reuse = TRUE,
  overwrite = TRUE,
  read_buckets = NULL
)
```

## Arguments

- mod_db:

  Path to a DuckDB \`.db\` file created by this package (e.g., from
  \`summarize_mod_reads()\`).

- input_table:

  Raw calls table, default calls. Requires sample_name, read_id, chrom,
  start and call_code; query_kmer selects CG calls when present.

- output_table:

  Character. Name of the output table to store classified reads
  (default: `"classified_reads"`).

- key_table:

  Database table or CSV/TSV/BED/Parquet annotation with chrom, start,
  end and mh_frac_case/mh_frac_control or
  avg_mh_frac_case/avg_mh_frac_control.

- case:

  Character string used to label case reads (e.g., \`"case"\`).

- control:

  Character string used to label control reads (e.g., \`"control"\`).

- meth_diff_threshold:

  Numeric value specifying the maximum difference in \`mh_frac\` allowed
  to match a reference fraction. Ties and distances outside this
  threshold do not vote.

- reads_table:

  Deprecated. Use `input_table` instead.

- table_name:

  Deprecated. Use `output_table` instead.

- min_cpgs:

  Minimum inside-region CpGs for a region vote.

- min_votes:

  Minimum unique CpG votes for a fragment label.

- vote_fraction:

  Required winning vote fraction, greater than one half.

- conflict:

  Mixed evidence policy: unknown (default) or majority. Contradictory
  overlapping-region votes always produce unknown.

- resume, reuse, overwrite:

  Resume jobs, reuse validated results, or replace after success.

- read_buckets:

  Optional read-hash bucket count per sample; NULL plans automatically.

## Value

Invisibly returns the `"mod_db"` object (connection closed on return)
with `current_table` set to `output_table`. The output table in the
database includes:

- `sample_name` – Sample identifier

- `read_id` – Unique read identifier

- `first_cpg_pos` – First CpG position of the read

- `last_cpg_pos` – Last CpG position of the read

- `mh_frac` – Methylation fraction of the read

- `classification` – `"case"`, `"control"`, or `"unknown"`

`last_result` is set to a tibble with columns `classification` and `n`
(read count per class).

## Details

This function runs entirely in SQL for scalability. It performs an
interval join between the \`reads\` table and the key table on \`chrom\`
and CpG position range, then classifies each read based on proximity of
\`mh_frac\` to either \`avg_mh_frac_control\` or \`avg_mh_frac_case\`.

Input must contain raw calls. If query_kmer is present, only CG calls
vote; otherwise the input is assumed to contain CpGs. Only m, h and
unmodified (-) calls are informative. Whole-read fractions are not valid
classifier inputs. A durable read-hash layout keeps complete sample/read
identities together. The output includes one label per fragment and
vote/conflict counts. A companion table named output_table_evidence
retains per-region inside-CpG evidence. Overlapping annotations cannot
multiply a CpG vote. Outside-region calls do not vote.

## Examples

``` r
if (FALSE) { # \dontrun{
classify_mod_reads(
  mod_db = "my_data.mod.db",
  key_table = "key_table.csv",
  case = "treated",
  control = "untreated",
  meth_diff_threshold = 0.1
)
} # }
```
