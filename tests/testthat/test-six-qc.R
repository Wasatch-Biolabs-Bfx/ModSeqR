test_that('all-locus moments reproduce correlation and PCA and resume', {
 td<-tempfile();dir.create(td);on.exit(unlink(td,recursive=TRUE))
 db<-.modhelper_connectDB(.storage_fixture(td));on.exit(disconnect_mod_db(db),add=TRUE);con<-.get_con(db)
 set.seed(24);x<-matrix(runif(4*30),30,4);x[c(3,44)]<-NA
 d<-expand.grid(start=1:30,sample_name=LETTERS[1:4]);d$chrom<-'chr1';d$end<-d$start+1;d$mh_frac<-as.vector(x)
 DBI::dbWriteTable(con,'q',d)
 a<-.mod_qc_exact(db,'q','mh_frac',components=3)
 expect_equal(unname(a$correlation),cor(x,use='pairwise.complete.obs'),tolerance=1e-10)
 missing<-which(is.na(x),arr.ind=TRUE);x[missing]<-rowMeans(x,na.rm=TRUE)[missing[,1]]
 ref<-prcomp(t(scale(x)),rank.=3)
 expect_equal(a$pca$sdev,ref$sdev,tolerance=1e-7)
 expect_equal(unname(tcrossprod(a$pca$x)),unname(tcrossprod(ref$x)),tolerance=1e-8)
 expect_equal(.mod_qc_exact(db,'q','mh_frac')$loci,30)
 expect_no_error(plot_mod_pca(db,'q',mode='exact',plot=FALSE))
 expect_no_error(calc_mod_samplecor(db,'q',mode='exact',plot=FALSE))
})
test_that('all-locus state resumes committed blocks without double counting', {
 td<-withr::local_tempdir();path<-file.path(td,'q.mod.db');.stat_fixture(path)
 db<-connect_mod_db(path,memory_limit='256MB',threads=1);on.exit(disconnect_mod_db(db));con<-.get_con(db)
 DBI::dbExecute(con,'ALTER TABLE p ADD COLUMN mh_frac DOUBLE')
 DBI::dbExecute(con,'UPDATE p SET mh_frac=mh_counts*1.0/num_calls+start*.001')
 with_mocked_bindings(.package='ModSeqR',.mod_block_bp=function() 4,{
  expect_error(with_mocked_bindings(.package='ModSeqR',.mod_batch_completed=function(...) stop('qc interrupted'),.mod_qc_exact(db,'p','mh_frac')),'qc interrupted')
  result<-.mod_qc_exact(db,'p','mh_frac')
  expect_equal(result$loci,15)
  expect_equal(result$used_loci,15)
  expect_equal(unname(result$correlation),matrix(1,4,4),tolerance=1e-8)
 })
})
