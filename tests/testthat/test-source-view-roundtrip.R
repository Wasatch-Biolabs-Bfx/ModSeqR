test_that('only associative UNION ALL grouping is ignored', {
  view <- function(x) paste0('CREATE VIEW calls AS ',x,';')
  a <- "SELECT 'A) UNION ALL (B' AS sample_name, x FROM t WHERE (x=1 OR x=2) AND y=3"
  b <- "SELECT 'O''Brien' AS sample_name, x FROM t"
  c <- 'SELECT "quoted UNION ALL identifier" FROM t'
  flat <- view(paste0('(',a,') UNION ALL (',b,') UNION ALL (',c,')'))
  balanced <- view(paste0('(((',a,') UNION ALL (',b,')) UNION ALL ((',c,')))'))
  expect_true(ModSeqR:::.mod_same_source_view(flat,balanced))
  expect_false(ModSeqR:::.mod_same_source_view(sub('x=2','x=4',balanced,fixed=TRUE),flat))
  expect_false(ModSeqR:::.mod_same_source_view(sub('(x=1 OR x=2) AND y=3','x=1 OR (x=2 AND y=3)',balanced,fixed=TRUE),flat))
  expect_false(ModSeqR:::.mod_same_source_view(sub('UNION ALL','UNION',balanced,fixed=TRUE),flat))
  expect_false(ModSeqR:::.mod_same_source_view(view(paste(a,'EXCEPT',b)),view(paste(a,'UNION ALL',b))))
  expect_false(ModSeqR:::.mod_same_source_view(view(paste0('(',a,') UNION ALL (',b,') LIMIT 1')),view(paste0('(',a,') UNION ALL (',b,')'))))
  expect_false(ModSeqR:::.mod_same_source_view(view(paste0('(',c,') UNION ALL (',b,') UNION ALL (',a,')')),flat))
  expect_false(ModSeqR:::.mod_same_source_view(NA_character_,NA_character_))
  expect_false(ModSeqR:::.mod_same_source_view(NULL,NULL))
  expect_null(ModSeqR:::.mod_union_all_leaves("SELECT 'unterminated"))
  expect_null(ModSeqR:::.mod_union_all_leaves('SELECT x /* UNION ALL */ FROM t'))
  expect_null(ModSeqR:::.mod_union_all_leaves("SELECT 'back\\slash'"))
})

test_that('reopened external cohorts retain manifest fingerprints and summary reuse', {
  td <- tempfile();dir.create(td)
  on.exit(unlink(td,recursive=TRUE),add=TRUE)
  files <- file.path(td,paste0('s',seq_len(18),'.ch3'))
  for(f in files) .write_test_ch3(f)
  db <- make_mod_db(setNames(files,paste0('S',seq_along(files))),file.path(td,'cohort'),memory_limit='256MB',threads=1)
  db <- ModSeqR:::.modhelper_connectDB(db)
  con <- ModSeqR:::.get_con(db)
  signature <- ModSeqR:::.mod_input_signature(con,'calls')
  summarize_mod_positions(db,output_table='p')
  run <- get_mod_run_status(db)$run_id
  disconnect_mod_db(db)
  db <- connect_mod_db(file.path(td,'cohort.mod.db'),memory_limit='256MB',threads=1)
  on.exit(disconnect_mod_db(db),add=TRUE)
  con <- ModSeqR:::.get_con(db)
  expect_true(ModSeqR:::.mod_canonical_sources(con))
  expect_identical(ModSeqR:::.mod_input_signature(con,'calls'),signature)
  expect_message(summarize_mod_positions(db,output_table='p'),'Reusing positions')
  expect_identical(get_mod_run_status(db)$run_id,run)
  legacy <- ModSeqR:::.mod_fingerprint(con,'SELECT * FROM calls')
  expect_true(ModSeqR:::.mod_is_content_signature(legacy))
  expect_false(ModSeqR:::.mod_is_content_signature(signature))
  expect_false(ModSeqR:::.mod_is_content_signature('not serialized data'))
  DBI::dbExecute(con,paste('UPDATE _modseqr_runs SET signature=',DBI::dbQuoteString(con,legacy),"WHERE output_table='p'"))
  expect_message(summarize_mod_positions(db,output_table='p'),'Reusing positions')
  expect_identical(get_mod_run_status(db)$run_id,run)
  expect_error(with_mocked_bindings(.package='ModSeqR',
    .mod_scoped_signature=function(...) legacy,
    .mod_batch_completed=function(...) stop('interrupt legacy job'),
    summarize_mod_positions(db,output_table='legacy_pending')), 'interrupt legacy job')
  summarize_mod_positions(db,output_table='legacy_pending')
  expect_equal(as.numeric(DBI::dbGetQuery(con,'SELECT COUNT(*) n FROM legacy_pending')$n),360)
  expect_true(all(get_mod_run_status(db)$status=='complete'))
  saved <- DBI::dbReadTable(con,'_modseqr_source_settings')$view_sql
  # A real predicate edit must not be mistaken for a harmless tree rewrite.
  changed <- sub('base_qual >= 10','base_qual >= 31',saved,fixed=TRUE)
  expect_false(identical(saved,changed))
  DBI::dbExecute(con,sub('CREATE VIEW calls','CREATE OR REPLACE VIEW calls',changed,fixed=TRUE))
  expect_false(ModSeqR:::.mod_canonical_sources(con))
  expect_false(identical(ModSeqR:::.mod_input_signature(con,'calls'),signature))
})
