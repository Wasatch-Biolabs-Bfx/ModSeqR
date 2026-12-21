# Usage: Rscript validate-fragment-recovery.R DENSE_COHORT_DIRECTORY
suppressPackageStartupMessages({library(ModSeqR);library(DBI);library(duckdb)})
root<-commandArgs(TRUE)[1]
con<-dbConnect(duckdb(file.path(root,'dense.mod.db'),read_only=TRUE,config=list(memory_limit='2GB',threads='2')))
snapshot<-readRDS(file.path(root,'interrupted-jobs.rds'))
baseline<-dbGetQuery(con,"SELECT result_signature FROM _modseqr_runs WHERE output_table='beta' AND status='complete'")
baseline_valid<-nrow(baseline)==1 && identical(ModSeqR:::.mod_input_signature(con,'beta'),baseline$result_signature[1])
snapshot$results$p_val<-pmax(snapshot$results$p_val,.Machine$double.xmin)
dbWriteTable(con,'saved_jobs',snapshot$jobs,temporary=TRUE)
dbWriteTable(con,'saved_results',snapshot$results,temporary=TRUE)
lost<-dbGetQuery(con,'SELECT COUNT(*) n FROM (SELECT * FROM saved_jobs EXCEPT SELECT * FROM _modseqr_jobs) t')$n
columns<-paste(dbQuoteIdentifier(con,names(snapshot$results)),collapse=',')
changed<-dbGetQuery(con,paste0('SELECT COUNT(*) n FROM (SELECT * FROM saved_results EXCEPT SELECT ',columns,' FROM beta_restart) t'))$n
diff<-dbGetQuery(con,'SELECT COUNT(*) n FROM ((SELECT * FROM beta EXCEPT ALL SELECT * FROM beta_restart) UNION ALL (SELECT * FROM beta_restart EXCEPT ALL SELECT * FROM beta)) t')$n
keys<-dbGetQuery(con,'SELECT COUNT(*) n,COUNT(DISTINCT(chrom,start,"end")) unique_keys FROM beta_restart')
stopifnot(baseline_valid,nrow(snapshot$jobs)>=3,nrow(snapshot$results)>0,lost==0,changed==0,diff==0,keys$n==keys$unique_keys)
plans<-dbGetQuery(con,paste('SELECT * FROM _modseqr_batch_plans WHERE run_id=',dbQuoteString(con,snapshot$run_id)))
write.csv(data.frame(saved_jobs=nrow(snapshot$jobs),saved_results=nrow(snapshot$results),lost_jobs=lost,changed_saved_results=changed,
 result_differences=diff,baseline_signature_valid=baseline_valid,loci=keys$n,min_batch_loci=min(plans$loci),max_batch_loci=max(plans$loci)),file.path(root,'recovery-validation.csv'),row.names=FALSE)
print(dbReadTable(con,'_modseqr_runs')[,c('kind','output_table','status')])
dbDisconnect(con,shutdown=TRUE)
message('PASS: hard-kill recovery retains committed results and exactly matches uninterrupted beta-binomial output')
