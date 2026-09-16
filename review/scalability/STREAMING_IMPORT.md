# Streaming server BAMs into local CH3 files

`stream-bam-to-ch3.py` runs a sequential, bounded-memory pipeline:

```
server BAM reader → SSH → local modkit extract calls → Arrow batches → CH3 shards
```

Neither a full BAM nor a full intermediate TSV is saved locally. The server only
needs Python 3 and read permission. Local requirements are Python 3, PyArrow and
modkit; the initial qualification used PyArrow 24.0.0 and modkit 0.4.5 on macOS.
The transport uses an existing authenticated SSH control socket, without storing
passwords in scripts or manifests.

## Preserved data and selection

New archives preserve complete read IDs, forward-oriented read positions,
alignment bounds, read length, base quality, alignment flags, modification calls,
their probabilities, canonical bases and the inferred-call indicator. Reads are
selected using modkit's primary-alignment default and `--mapped-only`.
`--no-filtering` retains low-confidence calls for downstream filtering and avoids
an initial threshold-estimation pass over a non-seekable BAM stream.

Two-base query context is extracted. CpG strand normalization matches
`make_mod_archive()`: forward CpG calls span `[position, position+2)` and reverse
CpG calls span `[position-1, position+1)`. Reverse calls at reference position zero
are counted and excluded, matching the existing converter. Other contexts retain
their single-base intervals. This uses query context, not a reference-FASTA CpG
filter. Alignment bounds are not claims about the physical insert's exact bounds.

The official [modkit extraction documentation](https://nanoporetech.github.io/modkit/intro_extract.html)
describes stream output, primary-alignment selection, mapped-only extraction and
the meaning of its output columns. The installed version's help was also checked.

## Storage, validation and restart

The default row group contains 131,072 rows; a CH3 shard contains at most
8,388,608 rows. The TSV reader uses 4 MiB input blocks, and modkit uses a
100-read queue with four threads. Input backpressure bounds queued data. These
settings are conservative limits, not a demonstrated throughput optimum for every
BAM or machine.

Each source's size and modification time must match the inventory before reading.
The reader checks the open file and pathname again at EOF. Both endpoints compute
SHA-256 over the streamed BAM bytes, and the byte count must match the inventory.
Publication requires successful SSH and modkit exit statuses, matching digests,
valid call coordinates/probabilities, nonzero output, and a modkit summary reporting
zero failed reads. Modkit's separately counted skipped reads include unselected
alignments and reads without modification information; those counts remain in logs.

Every closed CH3 shard has its Parquet row count checked and its own SHA-256 saved.
The archive is published to `samples/SAMPLE/` only after the entire source succeeds.
`complete.json` records source identity, settings, counts, checksums and the final
modkit diagnostics. Samples under `incomplete/` are not finished archives and must
not be ingested. AppleDouble `._*` files on ExFAT are metadata sidecars, not CH3
shards; use the filenames in `complete.json` when constructing an import list.

Restarting verifies completed sample checksums and skips them. A failed BAM restarts
from its beginning and replaces only the matching, script-owned incomplete output.
There is currently no within-BAM transfer checkpoint. Do not change extraction
settings or source identities within an existing output directory. An advisory
lock prevents two converters writing there simultaneously; `--wait-lock` queues a
second invocation behind the active one.

The writer checks a 50 GiB free-space reserve before each row group. A disk-space,
transport, source-change or validation failure stops that invocation with logs and
incomplete output retained. A source explicitly marked with `excluded_reason` in
the manifest is flagged in the queue and omitted; final status reports exclusions.
This is not a guarantee that the whole cohort fits in the available space.

## Invocation

The JSON inventory is a list of records containing `group`, absolute server `path`,
`bytes` and `mtime_ns` from the server's `stat()` call. Optional `excluded_reason`
records why an input requires attention. Separate source paths receive separate
sample identifiers; filenames are not evidence of independent biological donors.

```sh
python3 review/scalability/stream-bam-to-ch3.py \
  --manifest inventory.json \
  --output /Volumes/BigData/ModSeqR-server-data \
  --host USER@SERVER --socket ~/.ssh/shared.sock \
  --groups blood cfDNA HEK neurons sperm
```

Keep the Mac awake, the external drive mounted and the authenticated SSH master
connection open. The initial job was launched with `caffeinate -i` to prevent idle
sleep; that does not make a disconnected server or removed drive accessible.
Twenty-second progress messages include input bytes, output rows and observed
throughput. `progress.json` is the latest progress snapshot, while the worker log
records errors; a stale snapshot alone does not establish that the job is alive.

## Initial qualification, 2026-09-15

Five small BAM pilots were made by streaming the first 2,000 records from one file
in each selected folder. Their outputs contain 69,778 mapped calls in total. Every
shared archive column matches `make_mod_archive()` exactly, including full IDs,
coordinates, read positions and probabilities; source order is normalized before
comparison. Repeating the pipeline skipped all five verified completed samples.
The BAM pilot streams include secondary and supplementary records, low-confidence
calls, both reference strands and canonical/modified calls.

Four automated tests additionally cover CpG strand/zero-coordinate behavior, full
IDs and low-confidence retention, invalid probabilities, small shard boundaries,
disk-reserve rejection, and source identity/digest validation. Run them with:

```sh
python3 review/scalability/test-stream-bam-to-ch3.py
Rscript review/scalability/validate-stream-archive.R PILOT_TSV_DIR PILOT_OUTPUT_DIR REPORT.csv
```

The real source inventory contains 102 BAMs totaling 8.075 TB. One has an invalid
compression header and is flagged, leaving 101 queued sources. Existing CH3 files
are retained remotely; the inspected legacy archive shortens read IDs and lacks
read positions, so the queued conversion regenerates archives from usable BAMs.
The initial full blood stream ran at roughly 11–13 MiB/s. Its first completed shard
held 8,388,608 rows in 64 row groups (74,573,802 bytes); a row-group read confirmed
preserved 36-character IDs and fragment fields. A spot check measured approximately
152 MiB RSS for the Python converter and 24 MiB for modkit, not whole-run peaks.

Full-source conversion was still running when this implementation was committed.
These results validate the pilot and streaming setup, not completion or complete
biological validation of the dataset. Real inventories, source filenames, progress
and logs remain in ignored local files; the full CH3 outputs are on the external
drive. The package's statistical and analysis algorithms are unchanged.

## Parallel transfer check

A second, disjoint BAM was converted concurrently to test whether more local
workers improve throughput. During the initial overlap, the original stream fell
to roughly 9 MiB/s while the second averaged roughly 8 MiB/s, versus approximately
16–17 MiB/s for the original stream before the test. A bounded 512 MiB transfer-only
probe during the overlap averaged 5.48 MiB/s and competed with both conversions;
that probe's interval is not a clean two-worker comparison. After the test stream
finished, the original stream achieved 21.71 MiB/s over a 40-second interval.

These short observations use changing genomic content and different BAMs; they
are not a controlled scalability curve. They show no sustained aggregate gain
from two workers on this connection, and point to the shared transfer path as the
current constraint. Local and server transfer processes were not exhausting the
available CPU or memory. The original single-stream queue was therefore retained.

The 2,633,930,093-byte test BAM completed in 327.19 seconds, yielding 12,037,800
calls in 186,539,779 CH3 bytes. Its validated output was moved into the main
collection, where the normal queue will verify and skip it. No BAM transfer or
conversion is left duplicated by this test. Concurrent jobs on a faster connection
can use separate output directories and disjoint input manifests; the existing
directory lock must not be bypassed for overlapping writers.

## Stream failure containment

A source stream stopped partway through a BAM while modkit 0.4.5 repeatedly
logged a truncated-record error. The original free-space check ran only when
writing CH3 row groups, so a stalled data pipeline could still fill the drive
with diagnostics. The incomplete sample was not published.

An independent watchdog now checks upstream exit codes, feeder exceptions,
premature input EOF, free space, diagnostic size, and lack of input/output
progress. It kills both children on failure to release blocked pipe operations
and records a failed status. Defaults are a 300-second stall timeout and 256 MiB
per diagnostic log (`--stall-seconds`, `--max-log-mib`). A child process file-size
limit also prevents modkit logs from growing beyond the configured limit between
watchdog checks; its stdout pipe is unaffected. A failed sample stops the queue
for review and can be retried from its beginning. Data conversion settings and
completed-sample fingerprints are unchanged.

Tests cover stalled children, upstream and feeder failures, truncated input,
low disk space, log limits, progress-report failure, kernel enforcement, and
sample publication: a valid fixture completes, while a runaway logger stays
incomplete and leaves bounded diagnostics.

## Two-worker queue

`run-dual-stream.py --config JOB.json` maintains two conversion slots for a
shared manifest. Each slot invokes the bounded converter with four modkit
threads by default and has separate staging and logs. A single coordinator
owns the collection lock; a synchronized queue and per-sample locks prevent
duplicate assignments. Every newly completed shard is read back and checked
against its SHA-256 before atomic publication into the main `samples` folder.
Existing published samples are checked for matching provenance and shard size
when constructing the pending queue. A full rehash of old outputs is not
performed at every coordinator restart.

Configuration supplies `manifest`, `output`, `control`, `host`, and `socket`.
Optional resource settings are `threads_per_worker`, `min_free_gib`,
`max_log_mib`, and `stall_seconds`. Progress for both slots is recorded in
`control/status.json` and the collection's `progress.json`; individual worker
logs are retained in the control directory. Any worker failure stops new
assignments while the other in-flight sample is allowed to finish. Restarting
the same configuration reconstructs the pending queue from published outputs.

For a live transition, optional `main_handoff` identifies the old sequential
worker's PID, command marker, and sample to wait for before stopping its process
group. Its next incomplete sample, if any, is adopted and restarted. Optional
`pilot` identifies a pre-existing second worker and its verified-publication
marker; that worker occupies the second slot until it finishes, then the slot
starts drawing from the shared queue. The pilot sample is reserved throughout
the transition. Failed pilot adoption stops assignment and requires review.

The wired pilot initially measured about 40 MiB/s combined, versus roughly
24–33 MiB/s with one stream. This is a short observation on different genomic
segments, not a controlled or whole-cohort speedup estimate. The two-worker
configuration preserves the 50 GiB shared-volume reserve, 256 MiB per-log cap,
and five-minute no-progress timeout.
