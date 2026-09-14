test_that('window layouts preserve counts and recover after interruption or damage', {
  td <- withr::local_tempdir(); db <- .modhelper_connectDB(.storage_fixture(td))
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  d <- expand.grid(sample_name=c('same_prefix_A','same_prefix_B',"quoted'/name",'fourth'),start=0:19,stringsAsFactors=FALSE,KEEP.OUT.ATTRS=FALSE)
  d$chrom <- ifelse(d$start<10,'chr1','chr2');d$num_calls<-3L;d$m_counts<-1L
  DBI::dbWriteTable(con,'q',d)
  sig <- .mod_input_signature(con,'q')
  invoke <- function() .mod_window_layout(db,'q','SELECT * FROM q',sig,names(d),unique(d$sample_name))
  calls<-0
  with_mocked_bindings(.package='ModSeqR',.mod_engine_bytes=function(...) 1e6,{
    expect_error(with_mocked_bindings(.package='ModSeqR',.mod_batch_completed=function(...) {
      calls<<-calls+1;if(calls==2)stop('layout interrupted')
    },invoke()),'layout interrupted')
    layout <- invoke()
    rows <- function(x) DBI::dbGetQuery(con,paste(paste0('(',unlist(x),')'),collapse=' UNION ALL '))
    ordered <- function(x) {x<-x[order(x$sample_name,x$start),];rownames(x)<-NULL;x}
    expect_equal(ordered(rows(layout)),ordered(d))
    directory <- file.path(dirname(db$db_file),DBI::dbReadTable(con,'_modseqr_layouts')$relative_path)
    files <- list.files(directory,pattern='\\.parquet$',recursive=TRUE,full.names=TRUE)
    timestamps <- file.info(files)$mtime
    expect_equal(invoke(),layout)
    expect_equal(file.info(files)$mtime,timestamps)
    connection <- file(files[1],'ab');writeBin(as.raw(1:8),connection);close(connection)
    expect_equal(ordered(rows(invoke())),ordered(d))
    expect_equal(file.info(files[-1])$mtime,timestamps[-1])
  })
})

test_that('large window cohorts use partitioned summaries and protect active layouts', {
  td <- withr::local_tempdir(); db <- .modhelper_connectDB(.storage_fixture(td))
  on.exit(disconnect_mod_db(db));con <- .get_con(db)
  DBI::dbExecute(con,"CREATE TABLE p AS SELECT 'shared_prefix_'||i::VARCHAR sample_name,
    'chr1' chrom,j*1000 AS start,20::BIGINT num_calls,8::BIGINT m_counts,2::BIGINT h_counts,
    10::BIGINT mh_counts,10::BIGINT c_counts FROM range(32) s(i) CROSS JOIN range(32000) t(j)")
  invoke <- function() summarize_mod_windows(db,input_table='p',output_table='w',window_size=1000,step_size=1000,progress=FALSE)
  expect_error(with_mocked_bindings(.package='ModSeqR',.window_batch_completed=function(...) stop('window interrupted'),invoke()),'window interrupted')
  expect_true(DBI::dbExistsTable(con,'_modseqr_layouts'))
  expect_false(any(prune_mod_storage(db,layouts=TRUE)$type=='directory'))
  invoke()
  check <- DBI::dbGetQuery(con,'SELECT COUNT(*) n,COUNT(*) FILTER (WHERE "end"!=start+1000 OR num_sites!=1 OR num_calls!=20 OR mh_counts!=10) bad FROM w')
  expect_equal(check$n,1024000)
  expect_equal(check$bad,0)
  expect_true(any(prune_mod_storage(db,layouts=TRUE)$type=='directory'))
})

test_that('distribution caches participate in explicit cache pruning', {
  td <- withr::local_tempdir();db <- .modhelper_connectDB(.storage_fixture(td))
  on.exit(disconnect_mod_db(db))
  db <- summarize_mod_positions(db)
  cache <- plot_mod_cov(db,plot=FALSE)$last_result$cache$table
  expect_true(cache %in% prune_mod_storage(db,caches=TRUE)$name)
})

test_that('window layout ownership survives lower-memory recovery and project moves', {
  td <- withr::local_tempdir();db <- .modhelper_connectDB(.storage_fixture(td))
  on.exit(disconnect_mod_db(db));con <- .get_con(db)
  d <- expand.grid(sample_name=LETTERS[1:4],start=1:30,stringsAsFactors=FALSE,KEEP.OUT.ATTRS=FALSE)
  d$chrom<-'chr1';d$num_calls<-2L
  DBI::dbWriteTable(con,'q',d);sig<-.mod_input_signature(con,'q')
  build <- function(object=db) .mod_window_layout(object,'q','SELECT * FROM q',sig,names(d),LETTERS[1:4])
  calls<-0
  with_mocked_bindings(.package='ModSeqR',.mod_engine_bytes=function(...) 128e6,{
    expect_error(with_mocked_bindings(.package='ModSeqR',.mod_batch_completed=function(...) {
      calls<<-calls+1;stop('after chunk')
    },build()),'after chunk')
  })
  directory<-file.path(dirname(db$db_file),DBI::dbReadTable(con,'_modseqr_layouts')$relative_path)
  # Force rebuild of the same ownership chunk under a smaller writer budget.
  unlink(file.path(directory,'chunk_1.rds'))
  with_mocked_bindings(.package='ModSeqR',.mod_engine_bytes=function(...) 1e6,layout<-build())
  expect_equal(length(list.dirs(file.path(directory,'chunk_1'),recursive=FALSE)),4)
  packed<-file.path(td,'packed');pack_mod_project(db,packed)
  moved<-open_mod_project(packed,memory_limit='256MB',threads=1)
  on.exit(disconnect_mod_db(moved),add=TRUE)
  relocated<-build(moved)
  expect_true(all(grepl('packed',unlist(relocated),fixed=TRUE)))
  actual<-DBI::dbGetQuery(.get_con(moved),paste(paste0('(',unlist(relocated),')'),collapse=' UNION ALL '))
  expect_equal(nrow(actual),nrow(d))
  expect_equal(sum(actual$num_calls),sum(d$num_calls))
})
