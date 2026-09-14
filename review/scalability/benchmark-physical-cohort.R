# Physical-file engineering fixture, not simulated independent biological donors.
# Usage: Rscript benchmark-physical-cohort.R DIRECTORY [400] [1000000] [STAGE]
# STAGE: generate, import, positions, windows, qc, logistic, validate, or all.
# One million candidate sites per sample across GRCh38 primary chr1-22/X spans;
# deliberately sparse, 2-4 calls/site. No sequence or fragment realism is implied.
suppressPackageStartupMessages({library(DBI);library(duckdb)})
a<-commandArgs(TRUE);stopifnot(length(a)>=1)
out<-a[1];n<-if(length(a)>1)as.integer(a[2]) else 400L
sites<-if(length(a)>2)as.integer(a[3]) else 1000000L
stage<-if(length(a)>3)a[4] else 'all'
stopifnot(is.finite(n),n>=4,n%%2==0,is.finite(sites),sites>=1000,
 stage %in% c('generate','import','positions','windows','qc','logistic','validate','all'))
dir.create(out,recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,'ch3'),showWarnings=FALSE)
dir.create(file.path(out,'scratch'),showWarnings=FALSE)
con<-dbConnect(duckdb(),config=list(memory_limit='2GB',threads='2',temp_directory=file.path(out,'scratch'),max_temp_directory_size='16GB'))

# GRCh38 primary chromosome lengths, fixture coordinates only (no sequence).
# https://hgdownload.soe.ucsc.edu/goldenPath/hg38/bigZips/hg38.chrom.sizes
lengths<-c(248956422,242193529,198295559,190214555,181538259,170805979,159345973,145138636,138394717,133797422,135086622,133275309,114364328,107043718,101991189,90338345,83257441,80373285,58617616,64444167,46709983,50818468,156040895)
chroms<-data.frame(chrom=paste0('chr',c(1:22,'X')),len=lengths,sites=pmax(1,floor(sites*lengths/sum(lengths))))
dbWriteTable(con,'chroms',chroms)
parameters<-list(samples=n,candidate_sites=sites,fixture_version=1L)
parameter_file<-file.path(out,'fixture-parameters.rds')
if(file.exists(parameter_file))stopifnot(identical(readRDS(parameter_file),parameters)) else saveRDS(parameters,parameter_file)
f<-file.path(out,'generation.csv')
if(stage %in% c('generate','all')) for(s in seq_len(n)){
 p<-file.path(out,'ch3',sprintf('synthetic_%04d.ch3',s));marker<-paste0(p,'.ready')
 if(file.exists(marker)&&file.exists(p))next
 partial<-paste0(p,'.partial');if(file.exists(partial))unlink(partial)
 t<-proc.time()[['elapsed']]
 # Each file is newly encoded with its own read IDs, coverage/missingness,
 # call codes and probabilities. Hash variation is deterministic within DuckDB.
 sql<-sprintf("COPY (SELECT 'synthetic_%04d_'||chrom||'_'||i::VARCHAR read_id,chrom,
  FLOOR(i*len/sites)::BIGINT AS start,(FLOOR(i*len/sites)+1)::BIGINT AS \"end\",
  'CG' query_kmer,CASE WHEN hash(%d,chrom,i,k)%%100<10 THEN 'h'
    WHEN hash(%d,chrom,i,k)%%100<%d THEN 'm' ELSE '-' END call_code,
  (100+hash(%d,i)%%10000)::INTEGER read_length,
  (.91+(hash(%d,i,k)%%90)*.001)::DOUBLE call_prob,
  (20+hash(%d,i,k)%%20)::INTEGER base_qual,0 flag
  FROM chroms CROSS JOIN LATERAL range(sites::BIGINT) r(i) CROSS JOIN range(4) c(k)
  WHERE hash(%d,chrom,i)%%23<>0 AND k<(2+hash(%d,chrom,i)%%3)
  ORDER BY chrom,start) TO %s (FORMAT parquet, COMPRESSION zstd, ROW_GROUP_SIZE 32768)",s,s,s,if(s<=n/2)65 else 50,s,s,s,s,s,dbQuoteString(con,partial))
 dbExecute(con,sql);stopifnot(file.rename(partial,p))
 rows<-dbGetQuery(con,paste('SELECT sum(row_group_num_rows)::DOUBLE n FROM (SELECT DISTINCT row_group_id,row_group_num_rows FROM parquet_metadata(',dbQuoteString(con,p),')) t'))$n
 record<-data.frame(sample=s,sites=sum(chroms$sites),rows,bytes=file.info(p)$size,seconds=proc.time()[['elapsed']]-t)
 write.table(record,f,sep=',',row.names=FALSE,col.names=!file.exists(f),append=file.exists(f));writeLines('complete',marker)
 message('Generated ',s,'/',n,': ',round(record$bytes/1e6),' MB; ',round(record$seconds,1),' s')
}

dbDisconnect(con,shutdown=TRUE)
if(stage=='generate')quit(status=0)
suppressPackageStartupMessages(library(ModSeqR))
configure_mod_resources('8GB',r_mb=256,block_bp=100000000,spill_limit='16GB')
files<-setNames(file.path(out,'ch3',sprintf('synthetic_%04d.ch3',seq_len(n))),sprintf('synthetic_%04d',seq_len(n)))
stopifnot(all(file.exists(files)),all(file.exists(paste0(files,'.ready'))))
path<-file.path(out,'physical.mod.db')
record<-function(label,expr){
 t<-proc.time()[['elapsed']];value<-force(expr)
 row<-data.frame(stage=label,samples=n,seconds=proc.time()[['elapsed']]-t)
 f<-file.path(out,'pipeline-timings.csv')
 write.table(row,f,sep=',',row.names=FALSE,col.names=!file.exists(f),append=file.exists(f))
 saveRDS(get_mod_resources(),file.path(out,paste0(label,'-resources.rds')))
 message('COMPLETE ',label,': ',row$seconds,' seconds')
 value
}
if(stage %in% c('import','all')){
 if(!file.exists(path))record('import',make_mod_db(files,path,storage='external',memory_limit='4GB',threads=2,temp_dir=file.path(out,'scratch')))
 if(stage=='import')quit(status=0)
}
db<-connect_mod_db(path,memory_limit='4GB',threads=2,temp_dir=file.path(out,'scratch'));con<-ModSeqR:::.get_con(db)
stopifnot(setequal(get_mod_sources(db)$sample_name,names(files)))
if(stage %in% c('positions','all'))record('positions',summarize_mod_positions(db,output_table='positions'))
# A 1 kb step limits output amplification while exercising all 23 chromosome spans.
if(stage %in% c('windows','all'))record('windows',summarize_mod_windows(db,input_table='positions',output_table='windows',window_size=1000,step_size=1000))
if(stage %in% c('qc','all')){
 for(col in c('num_calls','mh_frac')){
  fun<-function(...)if(col=='num_calls')plot_mod_cov(db,'windows',plot=FALSE,...)$last_result else plot_mod_modfrac(db,'windows',plot=FALSE,...)$last_result
  first<-record(paste0(col,'_cache_build'),fun())
  second<-record(paste0(col,'_cache_validate'),fun())
  stopifnot(second$cache$reused,identical(first$bins,second$bins),identical(first$summary,second$summary))
 }
}
if(stage %in% c('logistic','all'))record('logistic',calc_mod_diff(db,input_table='windows',output_table='logistic',cases=names(files)[seq_len(n/2)],controls=names(files)[seq.int(n/2+1,n)],calc_type='log_reg',mod_type='mh'))
if(stage %in% c('validate','all'))record('validate',{
 sources<-get_mod_sources(db,verify_checksum=TRUE)
 stopifnot(nrow(sources)==n,length(unique(sources$checksum))==n)
 raw<-dbGetQuery(con,'SELECT sample_name,COUNT(*)::DOUBLE n FROM calls GROUP BY sample_name ORDER BY sample_name')
 pos<-dbGetQuery(con,'SELECT sample_name,SUM(num_calls)::DOUBLE n,COUNT(*)::DOUBLE sites FROM positions GROUP BY sample_name ORDER BY sample_name')
 win<-dbGetQuery(con,'SELECT sample_name,SUM(num_calls)::DOUBLE n,COUNT(*)::DOUBLE windows,SUM(num_sites)::DOUBLE sites FROM windows GROUP BY sample_name ORDER BY sample_name')
 stopifnot(identical(raw$sample_name,pos$sample_name),identical(raw$n,pos$n),identical(raw$n,win$n),identical(pos$sites,win$sites))
 # Every covered site belongs to exactly one nonoverlapping window.
 # Compare selected windows directly against the raw calls.
 chosen<-dbGetQuery(con,"SELECT * FROM windows WHERE sample_name IN ('synthetic_0001','synthetic_0200','synthetic_0400') QUALIFY ROW_NUMBER() OVER (PARTITION BY sample_name,chrom ORDER BY start)<=2")
 dbWriteTable(con,'validation_windows',chosen,overwrite=TRUE)
 ref<-dbGetQuery(con,"SELECT w.sample_name,w.chrom,w.start,COUNT(*)::DOUBLE num_calls,SUM(c.call_code='m')::DOUBLE m_counts,SUM(c.call_code='h')::DOUBLE h_counts FROM validation_windows w JOIN calls c ON c.sample_name=w.sample_name AND c.chrom=w.chrom AND c.start>=w.start AND c.start<w.\"end\" GROUP BY w.sample_name,w.chrom,w.start ORDER BY 1,2,3")
 observed<-dbGetQuery(con,'SELECT sample_name,chrom,start,num_calls::DOUBLE num_calls,m_counts::DOUBLE m_counts,h_counts::DOUBLE h_counts FROM validation_windows ORDER BY 1,2,3')
 stopifnot(isTRUE(all.equal(ref,observed,check.attributes=FALSE)))
 write.csv(data.frame(samples=n,raw_rows=sum(raw$n),position_rows=sum(pos$sites),window_rows=sum(win$windows),source_bytes=sum(file.info(files)$size),database_bytes=file.info(path)$size,checked_windows=nrow(ref)),file.path(out,'validation.csv'),row.names=FALSE)
 write.csv(merge(pos,win,by='sample_name',suffixes=c('_position','_window')),file.path(out,'per-sample-validation.csv'),row.names=FALSE)
})
disconnect_mod_db(db)
