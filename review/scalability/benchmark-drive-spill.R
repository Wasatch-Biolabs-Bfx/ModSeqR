# Usage: Rscript benchmark-drive-spill.R SCRATCH_DIRECTORY RESULT_DIRECTORY
suppressPackageStartupMessages({library(DBI);library(duckdb)})
a<-commandArgs(TRUE);stopifnot(length(a)==2)
dir.create(a[1],recursive=TRUE,showWarnings=FALSE);dir.create(a[2],recursive=TRUE,showWarnings=FALSE)
con<-dbConnect(duckdb(config=list(memory_limit='128MB',threads='2',temp_directory=a[1],max_temp_directory_size='8GB')))
settings<-dbGetQuery(con,"SELECT current_setting('memory_limit') memory,current_setting('temp_directory') scratch")
print(settings);stopifnot(grepl('MiB|MB',settings$memory),normalizePath(settings$scratch)==normalizePath(a[1]))
dbExecute(con,"SET enable_profiling='json'")
dbExecute(con,paste('SET profiling_output=',dbQuoteString(con,file.path(a[2],'spill-profile.json'))))
t<-proc.time()[['elapsed']]
n<-15000000
result<-dbGetQuery(con,sprintf("SELECT SUM(v)::DOUBLE total,SUM(length(payload))::DOUBLE chars FROM (SELECT i v,repeat(md5(i::VARCHAR),2) payload FROM range(%d) t(i) ORDER BY hash(i)) s",n))
elapsed<-proc.time()[['elapsed']]-t
stopifnot(result$total==n*(n-1)/2,result$chars==n*64)
profile<-jsonlite::fromJSON(file.path(a[2],'spill-profile.json'),simplifyVector=FALSE)
stopifnot(profile$system_peak_temp_dir_size>0)
write.csv(data.frame(seconds=elapsed,rows=n,total=result$total,chars=result$chars,
 memory_setting=settings$memory,peak_spill_bytes=profile$system_peak_temp_dir_size,
 peak_buffer_bytes=profile$system_peak_buffer_memory),file.path(a[2],'spill-result.csv'),row.names=FALSE)
dbDisconnect(con,shutdown=TRUE)
message('PASS: spilled sort has exact aggregates; seconds=',elapsed)
