test_that('genomic preparation blocks preserve windows and position counts', {
  td<-withr::local_tempdir();db<-.storage_fixture(td);on.exit(disconnect_mod_db(db))
  db<-summarize_mod_positions(db,output_table='p',batch_size=3)
  expect_equal(get_mod_run_status(db)$completed_jobs,14)
  counts<-DBI::dbReadTable(.get_con(db),'p')
  expect_equal(nrow(counts),40)
  db<-summarize_mod_windows(db,input_table='p',output_table='w',window_size=13,step_size=5,batch_size=1,progress=FALSE)
  expected<-DBI::dbReadTable(.get_con(db),'w')
  db<-summarize_mod_windows(db,input_table='calls',output_table='raw',window_size=13,step_size=5,batch_size=1,use_cache=FALSE,progress=FALSE)
  actual<-DBI::dbReadTable(.get_con(db),'raw')
  norm<-function(x) x[order(x$sample_name,x$start),]
  expect_equal(norm(actual),norm(expected),ignore_attr=TRUE)
})
test_that('BH sorts narrow unique p-values and preserves nulls and ties', {
  con<-DBI::dbConnect(duckdb::duckdb());on.exit(DBI::dbDisconnect(con,shutdown=TRUE))
  p<-c(.01,.01,NA,1,.2,0,.4)
  DBI::dbWriteTable(con,'t',data.frame(id=seq_along(p),p_val=p,payload=letters[seq_along(p)]))
  DBI::dbWithTransaction(con,.mod_adjust_bh(con,'t'))
  out<-DBI::dbGetQuery(con,'SELECT * FROM t ORDER BY id')
  expect_equal(out$p_adjust[!is.na(p)],pmax(.Machine$double.xmin,p.adjust(p[!is.na(p)],'BH')))
  expect_true(is.na(out$p_adjust[3]))
})
test_that('engine allocations are shared and total-memory feedback is explicit', {
  old<-.mod_resources$config;on.exit({.mod_resources$config<-old;.mod_rebalance_engines()})
  configure_mod_resources('2GB',engine_fraction=.5,spill_limit='1GB')
  td<-withr::local_tempdir()
  for(n in c('a','b')) {c<-DBI::dbConnect(duckdb::duckdb(file.path(td,paste0(n,'.mod.db'))));DBI::dbDisconnect(c,shutdown=TRUE)}
  a<-connect_mod_db(file.path(td,'a.mod.db'),memory_limit='1GB');on.exit(disconnect_mod_db(a),add=TRUE)
  b<-connect_mod_db(file.path(td,'b.mod.db'),memory_limit='1GB');on.exit(disconnect_mod_db(b),add=TRUE)
  sizes<-vapply(get_mod_resources()$engines,function(e).mod_memory_bytes(e$memory_limit),numeric(1))
  expect_lte(sum(sizes),1e9)
  .mod_resources$last_check<-NULL
  expect_error(with_mocked_bindings(.package='ModSeqR',.mod_tree_rss=function() 3e9,.mod_resource_guard()),'total allowance')
})
