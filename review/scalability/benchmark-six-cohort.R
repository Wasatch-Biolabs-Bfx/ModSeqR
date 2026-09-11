# Synthetic cohort-shape probe; not whole-genome or real ONT qualification.
library(ModSeqR)
td<-tempfile('modseqr-cohort-');dir.create(td);path<-file.path(td,'cohort.mod.db')
con<-DBI::dbConnect(duckdb::duckdb(path,config=list(memory_limit='256MB',threads='2',temp_directory=file.path(td,'scratch'))))
DBI::dbExecute(con,"CREATE TABLE positions AS SELECT 'S'||sample sample_name,
 CASE WHEN locus<1000 THEN 'chr1' ELSE 'chr2' END chrom,(locus%1000)::BIGINT AS start,
 (locus%1000+1)::BIGINT AS \"end\",50::BIGINT num_calls,
 (10+hash(sample,locus)%30)::BIGINT mh_counts,0::BIGINT h_counts,
 (10+hash(sample,locus)%30)::BIGINT m_counts,
 (40-hash(sample,locus)%30)::BIGINT c_counts,
 (10+hash(sample,locus)%30)/50.0 mh_frac
 FROM range(400) a(sample) CROSS JOIN range(2000) b(locus)")
DBI::dbDisconnect(con,shutdown=TRUE)
configure_mod_resources(total_memory='12GB',r_mb=128,block_bp=1000,spill_limit='20GB')
db<-connect_mod_db(path,memory_limit='256MB',threads=2)
rows<-list()
measure<-function(stage,expr,output=NULL) {
 elapsed<-system.time(force(expr))[['elapsed']]
 n<-if(is.null(output)) NA else DBI::dbGetQuery(ModSeqR:::.get_con(db),paste('SELECT COUNT(*) n FROM',output))$n
 rows[[length(rows)+1]]<<-data.frame(stage=stage,samples=400,loci=2000,source_rows=800000,engine_mb=256,elapsed_seconds=elapsed,output_rows=n,rss_after_bytes=get_mod_resources()$rss_bytes)
}
measure('windows',summarize_mod_windows(db,input_table='positions',window_size=100,step_size=25,progress=FALSE),'windows')
for(method in c('log_reg','beta_bin')) measure(method,calc_mod_diff(db,input_table='positions',output_table=method,cases=paste0('S',200:399),controls=paste0('S',0:199),calc_type=method,loci_per_batch=100),method)
measure('exact_qc',run_mod_qc(db,input_table='positions',value=mh_frac,plot=FALSE,mode='exact',memory_mb=128))
write.csv(do.call(rbind,rows),'review/scalability/six-cohort-benchmark.csv',row.names=FALSE)
print(do.call(rbind,rows))
disconnect_mod_db(db);unlink(td,recursive=TRUE)
