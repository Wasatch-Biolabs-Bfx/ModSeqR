# Run with the reviewed package and optional reference packages on .libPaths().
library(ModSeqR)
stopifnot(requireNamespace('limma',quietly=TRUE),requireNamespace('glmmTMB',quietly=TRUE))
td<-tempfile();dir.create(td)
path<-file.path(td,'reference.mod.db');con<-DBI::dbConnect(duckdb::duckdb(path))
set.seed(287)
d<-expand.grid(sample_name=paste0('S',1:20),start=1:500,stringsAsFactors=FALSE)
d$chrom<-'chr1';d$end<-d$start+1;d$num_calls<-100
# Vary between-locus residual scales to exercise a finite EB prior.
latent<-rnorm(nrow(d))*rep(seq(.15,1.2,length.out=500),each=20)
d$mh_counts<-rbinom(nrow(d),100,plogis(latent))
DBI::dbWriteTable(con,'p',d);DBI::dbDisconnect(con,shutdown=TRUE)
db<-connect_mod_db(path,memory_limit='256MB',threads=1)
a<-calc_mod_model(db,paste0('S',11:20),paste0('S',1:10),input_table='p',output_table='eb',family='ebayes',loci_per_batch=17)
actual<-get_mod_table(a,'eb',max_rows=NULL)
actual<-actual[order(actual$start),]
y<-t(matrix(log2((d$mh_counts+.5)/(d$num_calls-d$mh_counts+.5)),20,500))
x<-model.matrix(~group,data.frame(group=factor(rep(c('control','case'),each=10),levels=c('control','case'))))
fit<-limma::eBayes(limma::lmFit(y,x))
stopifnot(isTRUE(all.equal(unname(actual$p_val),unname(fit$p.value[,2]),tolerance=1e-7)),isTRUE(all.equal(unique(actual$prior_variance),fit$s2.prior,tolerance=1e-7)))
cat('Empirical Bayes versus limma: max absolute p-value error =',max(abs(actual$p_val-fit$p.value[,2])),'\n')
cat('Estimated prior df =',unique(actual$prior_df),'; variance =',unique(actual$prior_variance),'\n')
cat('glmmTMB version:',as.character(packageVersion('glmmTMB')),'; TMB:',as.character(packageVersion('TMB')),'\n')
disconnect_mod_db(db);unlink(td,recursive=TRUE)
# Serial/parallel model parity and recovery with global empirical-Bayes prior.
library(testthat)
td<-tempfile();dir.create(td);path<-file.path(td,'models.mod.db')
con<-DBI::dbConnect(duckdb::duckdb(path));d<-d[d$start<=12,];d$chrom<-ifelse(d$start<=6,'chr1','chr2')
DBI::dbWriteTable(con,'p',d);DBI::dbDisconnect(con,shutdown=TRUE)
db<-connect_mod_db(path,memory_limit='512MB',threads=2)
metadata<-data.frame(sample_name=paste0('S',1:20),age=rep(1:10,2))
for(family in c('binomial','betabinomial','ebayes')) {
 invoke<-function(cores) calc_mod_model(db,paste0('S',11:20),paste0('S',1:10),metadata,
  design=~exp_group+age,input_table='p',output_table=paste0(family,cores),family=family,n_cores=cores,loci_per_batch=3)
 invoke(1)
 expect_error(with_mocked_bindings(.package='ModSeqR',.mod_batch_completed=function(...) stop('model parent interruption'),invoke(2)),'model parent interruption')
 invoke(2)
 a<-get_mod_table(db,paste0(family,1));b<-get_mod_table(db,paste0(family,2))
 a<-as.data.frame(a[order(a$chrom,a$start),]);b<-as.data.frame(b[order(b$chrom,b$start),]);rownames(a)<-rownames(b)<-NULL
 stopifnot(isTRUE(all.equal(a,b,tolerance=1e-8)))
 cat('PARALLEL MODEL RECOVERY MATCH:',family,'\n')
}
disconnect_mod_db(db);unlink(td,recursive=TRUE)
