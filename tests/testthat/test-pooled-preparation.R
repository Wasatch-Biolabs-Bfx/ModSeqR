test_that('group lookup preserves case precedence and source multiplicity', {
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown=TRUE))
  d <- data.frame(sample_name=c("a'quote","b","b","overlap","unknown",NA),id=1:6)
  DBI::dbWriteTable(con,'p',d)
  cases <- c("a'quote","overlap","overlap",NA)
  controls <- c('b','overlap','b',NA)
  input <- dplyr::tbl(con,'p')
  old <- input |> dplyr::mutate(exp_group=dplyr::case_when(
    sample_name %in% cases ~ 'case',sample_name %in% controls ~ 'control',TRUE ~ NA_character_)) |>
    dplyr::filter(!is.na(exp_group)) |> dplyr::arrange(id) |> dplyr::collect()
  got <- .mod_assign_groups(input,cases,controls) |> dplyr::arrange(id) |> dplyr::collect()
  expect_equal(got,old)
  expect_equal(nrow(got),4)
  expect_equal(nrow(dplyr::collect(.mod_assign_groups(input,character(),character()))),0)
})

test_that('early pooled preparation preserves results and stages only locus rows', {
  td <- withr::local_tempdir(); path <- file.path(td, 'pool.mod.db'); .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = '256MB', threads = 1)
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  # Unequal sample coverage and a duplicate row distinguish pooled fractions,
  # mean sample fractions, row counts and DISTINCT sample counts.
  DBI::dbExecute(con, "UPDATE p SET num_calls=num_calls+7 WHERE sample_name='A'")
  DBI::dbExecute(con, "INSERT INTO p SELECT * FROM p WHERE start=1 AND sample_name='A'")
  DBI::dbExecute(con, "DELETE FROM p WHERE start=2 AND sample_name IN ('C','D')")
  DBI::dbExecute(con, "UPDATE p SET num_calls=0,mh_counts=0 WHERE start=3")
  for (method in c('log_reg','fast_fisher','r_fisher','prop_z')) {
    invoke <- function(name) calc_mod_diff(db, input_table = 'p', output_table = name,
      cases = c('A','B'), controls = c('C','D'), calc_type = method, loci_per_batch = 3)
    with_mocked_bindings(.package = 'ModSeqR', .mod_pooled_kind = function(kind) FALSE, invoke('late'))
    original <- .mod_diff_batch_loci; staged <- 0
    with_mocked_bindings(.package = 'ModSeqR', .mod_diff_batch_loci = function(con, data_table, ...) {
      counts <- DBI::dbGetQuery(con, paste('SELECT COUNT(*) n,COUNT(DISTINCT _batch_id) loci FROM', data_table))
      expect_equal(counts$n, counts$loci)
      expect_false('sample_name' %in% names(DBI::dbGetQuery(con, paste('SELECT * FROM', data_table, 'LIMIT 0'))))
      staged <<- staged + as.numeric(counts$n)
      original(con, data_table, ...)
    }, invoke('early'))
    order_result <- function(name) DBI::dbGetQuery(con, paste('SELECT * FROM', name, 'ORDER BY chrom,start,"end"'))
    expect_equal(order_result('early'), order_result('late'), tolerance = 1e-12, info = method)
    expect_equal(staged, 15)
  }
})

test_that('pooled logistic keeps invalid-count and missing-group semantics', {
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d <- data.frame(start = rep(1:4,each=2), sample_name=rep(c('a','b'),4),
    exp_group=rep(c('case','control'),4), num_calls=c(10,10,10,10,0,0,NA,10),
    mod_counts=c(3,6,11,2,0,0,2,4))
  DBI::dbWriteTable(con,'p',d); input <- dplyr::tbl(con,'p')
  prepared <- .mod_pooled_prepare(input,'start','log_reg')
  a <- .calc_diff_logreg(input,'start'); b <- .calc_diff_logreg(prepared,'start')
  a <- a[order(a$start),]; b <- b[order(b$start),]
  expect_equal(a,b)
  expect_true(is.finite(a$p_val[1]))
  expect_true(all(is.na(a$p_val[-1])))
  fit <- glm(cbind(mod_counts,num_calls-mod_counts) ~ exp_group, d[1:2,], family=binomial())
  null <- update(fit, .~1)
  expect_equal(a$p_val[1],pchisq(deviance(null)-deviance(fit),1,lower.tail=FALSE),tolerance=1e-10)
})

test_that('pooled worker transfer and serial calculation agree', {
  td <- withr::local_tempdir(); path <- file.path(td,'parallel.mod.db'); .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit='1GB',threads=1)
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  for (method in c('log_reg','fast_fisher','r_fisher')) {
    calc_mod_diff(db,input_table='p',output_table='serial',cases=c('A','B'),controls=c('C','D'),calc_type=method)
    calc_mod_diff(db,input_table='p',output_table='parallel',cases=c('A','B'),controls=c('C','D'),calc_type=method,n_cores=2)
    expect_equal(DBI::dbGetQuery(con,'SELECT * FROM serial ORDER BY chrom,start'),
      DBI::dbGetQuery(con,'SELECT * FROM parallel ORDER BY chrom,start'),tolerance=1e-12)
  }
})

test_that('worker exports are compact, restartable, and retain coverage filtering', {
  td <- withr::local_tempdir(); path <- file.path(td,'export.mod.db'); .stat_fixture(path)
  db <- connect_mod_db(path,memory_limit='256MB',threads=1)
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  input <- .build_diff_in_dat(con,'p','mh_counts',c('A','B'),c('C','D'),NULL)
  dir <- file.path(td,'transfer');dir.create(file.path(dir,'input'),recursive=TRUE)
  .mod_export_worker_input(con,input,dir,c('chr1','chr2'),prepare_kind='log_reg')
  files <- list.files(file.path(dir,'input'),pattern='\\.parquet$',recursive=TRUE,full.names=TRUE)
  expect_length(files,2)
  query <- paste('SELECT * FROM read_parquet([',paste(.mod_qs(con,files),collapse=','),'])')
  d <- DBI::dbGetQuery(con,query)
  expect_equal(nrow(d),15)
  expect_false('sample_name' %in% names(d))
  stamps <- file.info(files)$mtime
  .mod_export_worker_input(con,input,dir,c('chr1','chr2'),prepare_kind='log_reg')
  expect_equal(file.info(files)$mtime,stamps)
})
