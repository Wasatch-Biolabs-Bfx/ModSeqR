# Run against an installed foundation build; use R_LIBS if needed.
# Arguments: baseline summarize_mod_windows.R, positions per sample, output CSV.
# Baseline: integration commit 02ae2637c983798cc0e5fe58c46d05290082b343.
# Sequential timings share a database/cache; this is a capacity probe, not a rigorous speed comparison.
library(ModSeqR)
library(DBI)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
positions <- as.integer(args[2])
stopifnot(!is.na(positions), positions > 0)
path <- tempfile(fileext='.mod.db')
c <- dbConnect(duckdb::duckdb(path,config=list(memory_limit='256MB',threads='2')))
dbExecute(c,paste0("CREATE TABLE calls AS SELECT 's' || s::VARCHAR AS sample_name, 'chr1' AS chrom,
  1001 + 10*i AS start, 1003 + 10*i AS \"end\", CASE WHEN i%3=0 THEN 'm' WHEN i%3=1 THEN 'h' ELSE '-' END AS call_code
  FROM range(20) a(s) CROSS JOIN range(", positions, ") b(i)"))
dbDisconnect(c,shutdown=TRUE)
m <- connect_mod_db(path,memory_limit='256MB',threads=2)
e <- new.env(parent=asNamespace('ModSeqR'))
sys.source(args[1], envir=e)
bench <- function(label, fn) {
  status <- 'complete'; msg <- ''
  elapsed <- system.time(tryCatch(fn(),error=function(e) {status <<- 'error'; msg <<- conditionMessage(e)}))['elapsed']
  data.frame(implementation=label,samples=20,positions_per_sample=positions,input_rows=20 * positions,
    logical_offset_rows=if(label=='integration') 2000 * positions else 0,memory_limit='256MB',threads=2,
    seconds=unname(elapsed),status=status,message=msg)
}
r <- rbind(bench('integration',function() e$summarize_mod_windows(m,output_table='old')),
           bench('foundation',function() summarize_mod_windows(m,output_table='new',batch_size=10000,progress=FALSE)))
print(r)
if(all(r$status=='complete')) {
  keys <- 'sample_name, chrom, start, "end", num_sites, num_calls, c_counts, m_counts, h_counts, mh_counts'
  old <- 'SELECT sample_name, chrom, start - 1 AS start, "end", num_sites, num_calls, c_counts, m_counts, h_counts, mh_counts FROM old'
  summarize <- function(source) dbGetQuery(ModSeqR:::.get_con(m),paste0('SELECT COUNT(*)::VARCHAR n, BIT_XOR(hash(',keys,'))::VARCHAR h FROM (',source,') s'))
  print(identical(summarize(old),summarize('SELECT * FROM new')))

}
write.csv(r,args[3],row.names=FALSE)
disconnect_mod_db(m); unlink(c(path,paste0(path,'.scratch')),recursive=TRUE)
