# Synthetic regional fragment cohort, not a sequence-based ONT simulator.
# Usage: Rscript benchmark-fragment-cohort.R DIRECTORY STAGE [400]
# STAGE: generate, import, positions, windows, beta, validate.
# GENERATE_LIMIT limits the samples generated in a pilot without changing identity.
suppressPackageStartupMessages({library(ModSeqR);library(DBI);library(duckdb)})
a<-commandArgs(TRUE);stopifnot(length(a)>=2)
out<-normalizePath(a[1],mustWork=FALSE);stage<-a[2];n<-if(length(a)>2)as.integer(a[3]) else 400L
stopifnot(n>=4,n%%2==0,stage%in%c('generate','import','positions','windows','beta','validate'))
dir.create(out,recursive=TRUE,showWarnings=FALSE)
for(d in c('ch3','scratch'))dir.create(file.path(out,d),showWarnings=FALSE)
parameters<-list(version=1L,samples=n,chroms=c('chr1','chr2','chr21','chr22'),span=5000000L,
 region_bp=5000L,window=1000L,step=100L,donor_phi=.05,seed=20260914L)
pf<-file.path(out,'parameters.rds')
if(file.exists(pf))stopifnot(identical(readRDS(pf),parameters)) else saveRDS(parameters,pf)
files<-setNames(file.path(out,'ch3',sprintf('fragment_%04d.ch3',seq_len(n))),sprintf('fragment_%04d',seq_len(n)))
record<-function(label,expr){t<-proc.time()[['elapsed']];value<-force(expr)
 f<-file.path(out,'timings.csv');r<-data.frame(stage=label,seconds=proc.time()[['elapsed']]-t)
 write.table(r,f,sep=',',row.names=FALSE,col.names=!file.exists(f),append=file.exists(f));message('COMPLETE ',label,': ',r$seconds,' s');value}
if(stage=='generate'){
 worker<-as.integer(Sys.getenv('GENERATE_WORKER','1'));workers<-as.integer(Sys.getenv('GENERATE_WORKERS','1'))
 stopifnot(worker>=1,worker<=workers,workers<=3)
 scratch<-file.path(out,'scratch',paste0('generator-',worker));dir.create(scratch,showWarnings=FALSE)
 con<-dbConnect(duckdb(config=list(memory_limit='2GB',threads='2',temp_directory=scratch,max_temp_directory_size='16GB')))
 set.seed(parameters$seed)
 regions<-expand.grid(block=0:999,chrom=parameters$chroms,stringsAsFactors=FALSE)
 regions$region_id<-seq_len(nrow(regions));regions$start<-regions$block*5000L
 regions$spacing<-sample(c(20L,75L,180L),nrow(regions),TRUE,c(.2,.5,.3))
 regions$gap<-runif(nrow(regions))<.05
 regions$mu<-runif(nrow(regions),.2,.8)
 regions$delta<-ifelse(runif(nrow(regions))<.2,sample(c(-.1,.1),nrow(regions),TRUE),0)
 tf<-file.path(out,'truth.rds');if(file.exists(tf))stopifnot(identical(readRDS(tf),regions)) else saveRDS(regions,tf)
 dbWriteTable(con,'regions',regions)
 dbExecute(con,"CREATE TABLE sites AS SELECT *,FLOOR(start/1000)::BIGINT bin FROM (SELECT chrom,region_id,(start+10+i*spacing)::BIGINT AS start FROM regions CROSS JOIN LATERAL range(CEIL(4990.0/spacing)::BIGINT) t(i) WHERE NOT gap AND i*spacing<4990) s")
 limit<-min(n,as.integer(Sys.getenv('GENERATE_LIMIT',n)))
 for(s in seq_len(limit)[(seq_len(limit)-1)%%workers==worker-1]){
  f<-files[s];marker<-paste0(f,'.rds');if(file.exists(f)&&file.exists(marker))next
  t<-proc.time()[['elapsed']];set.seed(parameters$seed+s)
  mu<-regions$mu+if(s<=n/2)regions$delta else 0
  donor<-data.frame(region_id=regions$region_id,mu=rbeta(nrow(regions),mu*19,(1-mu)*19),keep=runif(nrow(regions))>=.05)
  depth<-pmin(25,pmax(5,rlnorm(1,log(12)-.35^2/2,.35)))
  nreads<-ceiling(depth*5000000/(.2*167+.8*2000*exp(.6^2/2)))
  fragments<-lapply(parameters$chroms,function(chr){
   b<-sample(0:999,nreads,TRUE,prob=rlnorm(1000,-.5^2/2,.5))
   begin<-as.integer(b*5000+runif(nreads,0,5000))
   short<-runif(nreads)<.2
   len<-as.integer(pmin(15000,pmax(80,ifelse(short,rnorm(nreads,167,20),rlnorm(nreads,log(2000),.6)))))
   finish<-pmin(5000000L,begin+len)
   data.frame(chrom=chr,read_id=paste0(names(files)[s],'_',chr,'_',seq_len(nreads)),read_start=begin,read_end=finish,
    read_length=finish-begin,u=runif(nreads),base_qual=sample(20:40,nreads,TRUE),flag=sample(c(0L,16L),nreads,TRUE))
  })
  fragments<-do.call(rbind,fragments);dbWriteTable(con,'fragments',fragments,overwrite=TRUE);dbWriteTable(con,'donor',donor,overwrite=TRUE)
  partial<-paste0(f,'.partial');if(file.exists(partial))unlink(partial)
  sql<-paste0("COPY (WITH expanded AS (SELECT f.*,b.bin FROM fragments f CROSS JOIN LATERAL range(FLOOR(read_start/1000)::BIGINT,FLOOR((read_end-1)/1000)::BIGINT+1) b(bin)), joined AS (SELECT f.* EXCLUDE(bin),c.start,d.mu,(hash(f.read_id,c.start)%1000<50) flip FROM expanded f JOIN sites c ON f.chrom=c.chrom AND f.bin=c.bin AND c.start>=f.read_start AND c.start<f.read_end JOIN donor d ON c.region_id=d.region_id WHERE d.keep)
   SELECT read_id,chrom,start,start+1 AS \"end\",(start-read_start)::INTEGER read_position,read_start,read_end,read_length,'CG' query_kmer,
   CASE WHEN ((u<mu)<>flip) THEN CASE WHEN hash(read_id,start,3)%10=0 THEN 'h' ELSE 'm' END ELSE '-' END call_code,
   (.91+hash(read_id,start,4)%90*.001)::DOUBLE call_prob,base_qual,flag FROM joined ORDER BY chrom,start,read_id) TO ",dbQuoteString(con,partial)," (FORMAT parquet,COMPRESSION zstd,ROW_GROUP_SIZE 32768)")
  dbExecute(con,sql);stopifnot(file.rename(partial,f))
  meta<-dbGetQuery(con,paste0('SELECT SUM(row_group_num_rows)::DOUBLE AS n FROM (SELECT DISTINCT row_group_id,row_group_num_rows FROM parquet_metadata(',dbQuoteString(con,f),')) t'))
  info<-data.frame(sample_name=names(files)[s],depth_target=depth,fragments=nrow(fragments),rows=meta$n,bytes=file.info(f)$size,seconds=proc.time()[['elapsed']]-t)
  saveRDS(info,marker);message('Generated ',s,'/',n,': ',format(info$rows,big.mark=','),' calls; ',round(info$seconds,1),' s')
 }
 infos<-lapply(paste0(files,'.rds')[file.exists(paste0(files,'.rds'))],readRDS)
 write.csv(do.call(rbind,infos),file.path(out,'generation.csv'),row.names=FALSE)
 dbDisconnect(con,shutdown=TRUE);quit(status=0)
}
stopifnot(all(file.exists(files)),all(file.exists(paste0(files,'.rds'))))
configure_mod_resources('8GB',r_mb=256,block_bp=1000000,spill_limit='32GB')
path<-file.path(out,'dense.mod.db')
if(stage=='import'){
 record('import',make_mod_db(files,path,storage='external',min_read_length=50,min_call_prob=.9,min_base_qual=10,memory_limit='4GB',threads=2,temp_dir=file.path(out,'scratch')))
 quit(status=0)
}
db<-connect_mod_db(path,memory_limit=Sys.getenv('ENGINE_MEMORY','4GB'),threads=2,temp_dir=file.path(out,'scratch'));con<-ModSeqR:::.get_con(db)
if(stage=='positions')record('positions',summarize_mod_positions(db,output_table='positions'))
if(stage=='windows')record('windows',summarize_mod_windows(db,input_table='positions',output_table='windows',window_size=1000,step_size=100))
if(stage=='beta'){
 # Optional controlled interruption occurs only after a transaction has committed.
 # Persist a manifest of jobs so the recovery validator can prove they survived.
 interrupt_after<-as.integer(Sys.getenv('INTERRUPT_AFTER_BATCHES','0'));count<-0L
 if(interrupt_after>0){
  ns<-asNamespace('ModSeqR');old<-get('.mod_batch_completed',ns)
  hook<-function(run_id,unit){old(run_id,unit);count<<-count+1L;if(count==interrupt_after){
   jobs<-DBI::dbGetQuery(con,paste('SELECT * FROM _modseqr_jobs WHERE run_id=',DBI::dbQuoteString(con,run_id)))
   result<-DBI::dbGetQuery(con,paste('SELECT result_table FROM _modseqr_runs WHERE run_id=',DBI::dbQuoteString(con,run_id)))$result_table
   saveRDS(list(run_id=run_id,jobs=jobs,results=DBI::dbReadTable(con,result)),file.path(out,'interrupted-jobs.rds'))
   writeLines(as.character(Sys.getpid()),file.path(out,'interrupt-ready.txt'))
   message('INTERRUPT READY after ',count,' committed batches')
   repeat Sys.sleep(1)
  }}
  unlockBinding('.mod_batch_completed',ns);assign('.mod_batch_completed',hook,ns);lockBinding('.mod_batch_completed',ns)
 }
 record(Sys.getenv('BETA_OUTPUT','beta'),calc_mod_diff(db,input_table='windows',output_table=Sys.getenv('BETA_OUTPUT','beta'),cases=names(files)[seq_len(n/2)],controls=names(files)[seq.int(n/2+1,n)],calc_type='beta_bin',min_samples=20))
 saveRDS(get_mod_resources(),file.path(out,'beta-resources.rds'))
}
if(stage=='validate')record('validate',{
 sources<-get_mod_sources(db,verify_checksum=TRUE);stopifnot(nrow(sources)==n,length(unique(sources$checksum))==n)
 totals<-dbGetQuery(con,'SELECT sample_name,SUM(num_calls)::DOUBLE calls,COUNT(*)::DOUBLE positions FROM positions GROUP BY sample_name ORDER BY sample_name')
 generated<-do.call(rbind,lapply(paste0(files,'.rds'),readRDS));generated<-generated[order(generated$sample_name),]
 # Interval-end truncation creates a few fragments shorter than the explicit
 # 50-base import threshold. Verify those exclusions independently from CH3.
 dbWriteTable(con,'validation_source_files',data.frame(sample_name=names(files),path=unname(files)),overwrite=TRUE)
 paths<-paste(dbQuoteString(con,unname(files)),collapse=',')
 raw_counts<-dbGetQuery(con,paste0('SELECT m.sample_name,COUNT(*)::DOUBLE raw_calls,COUNT(*) FILTER(WHERE c.read_length>=50 AND c.call_prob>=.9 AND c.base_qual>=10)::DOUBLE retained_calls FROM read_parquet([',paths,'],filename=true) c JOIN validation_source_files m ON c.filename=m.path GROUP BY 1 ORDER BY 1'))
 stopifnot(identical(totals$sample_name,generated$sample_name),identical(raw_counts$sample_name,generated$sample_name),
  identical(raw_counts$raw_calls,generated$rows),identical(totals$calls,raw_counts$retained_calls))
 write.csv(raw_counts,file.path(out,'raw-filter-validation.csv'),row.names=FALSE)
 keys<-dbGetQuery(con,'SELECT COUNT(*)::DOUBLE n,COUNT(DISTINCT(sample_name,chrom,start,"end"))::DOUBLE unique_keys FROM windows')
 stopifnot(keys$n==keys$unique_keys)
 samples<-names(files)[unique(c(1,n/2,n))]
 q<-paste(dbQuoteString(con,samples),collapse=',')
 dbExecute(con,paste0('CREATE OR REPLACE TABLE validation_windows AS SELECT * FROM windows WHERE sample_name IN (',q,') AND start IN (0,100,4500,4900,5000,4999000,4999900)'))
 metrics<-c('num_calls','m_counts','h_counts','mh_counts','c_counts')
 refs<-dbGetQuery(con,paste0('SELECT w.sample_name,w.chrom,w.start,COUNT(*)::DOUBLE num_sites,',paste(paste0('SUM(p.',metrics,')::DOUBLE ',metrics),collapse=','),' FROM validation_windows w JOIN positions p ON p.sample_name=w.sample_name AND p.chrom=w.chrom AND p.start>=w.start AND p.start<w."end" GROUP BY 1,2,3 ORDER BY 1,2,3'))
 got<-dbGetQuery(con,paste0('SELECT sample_name,chrom,start,num_sites::DOUBLE num_sites,',paste(paste0(metrics,'::DOUBLE ',metrics),collapse=','),' FROM validation_windows ORDER BY 1,2,3'))
 stopifnot(isTRUE(all.equal(refs,got,check.attributes=FALSE)))
 rawrefs<-lapply(samples,function(sample){
  DBI::dbGetQuery(con,paste0('SELECT w.sample_name,w.chrom,w.start,COUNT(DISTINCT c.start)::DOUBLE num_sites,COUNT(*)::DOUBLE num_calls,',
   "SUM(c.call_code='m')::DOUBLE m_counts,SUM(c.call_code='h')::DOUBLE h_counts,SUM(c.call_code IN ('m','h'))::DOUBLE mh_counts,SUM(c.call_code='-')::DOUBLE c_counts ",
   'FROM validation_windows w JOIN read_parquet(',dbQuoteString(con,files[[sample]]),') c ON c.chrom=w.chrom AND c.start>=w.start AND c.start<w."end" WHERE w.sample_name=',dbQuoteString(con,sample),' AND c.read_length>=50 AND c.call_prob>=.9 AND c.base_qual>=10 GROUP BY 1,2,3 ORDER BY 1,2,3'))})
 rawrefs<-do.call(rbind,rawrefs);rawrefs<-rawrefs[order(rawrefs$sample_name,rawrefs$chrom,rawrefs$start),];rownames(rawrefs)<-NULL
 stopifnot(isTRUE(all.equal(rawrefs,got,check.attributes=FALSE)))
 # Check genomic-relative read offsets and multi-CpG fragments, not sequence/strand fidelity.
 f<-files[1];frag<-dbGetQuery(con,paste0('SELECT COUNT(*)::DOUBLE calls,COUNT(DISTINCT read_id)::DOUBLE reads,COUNT(*) FILTER(WHERE start<read_start OR start>=read_end OR read_position<>start-read_start)::DOUBLE invalid FROM read_parquet(',dbQuoteString(con,f),')'))
 stopifnot(frag$invalid==0,frag$calls>frag$reads)
 write.csv(totals,file.path(out,'per-sample-counts.csv'),row.names=FALSE)
 stats<-dbGetQuery(con,'SELECT fit_status,COUNT(*) n FROM beta GROUP BY fit_status ORDER BY fit_status');write.csv(stats,file.path(out,'fit-status.csv'),row.names=FALSE)
 p<-dbGetQuery(con,'SELECT p_val,p_adjust FROM beta');stopifnot(isTRUE(all.equal(p$p_adjust,p.adjust(p$p_val,"BH"),tolerance=1e-12)))
 write.csv(data.frame(samples=n,raw_calls=sum(generated$rows),retained_calls=sum(totals$calls),filtered_calls=sum(generated$rows)-sum(totals$calls),positions=sum(totals$positions),windows=keys$n,beta_loci=nrow(p),checked_windows=nrow(got),source_bytes=sum(generated$bytes),database_bytes=file.info(path)$size),file.path(out,'validation.csv'),row.names=FALSE)
})
disconnect_mod_db(db)
