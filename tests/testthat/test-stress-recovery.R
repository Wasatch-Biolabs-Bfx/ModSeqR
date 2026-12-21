test_that('memory accounting includes registered workers after OS reparenting', {
  processes <- data.frame(pid = c(10, 11, 20, 21, 99), ppid = c(1, 10, 1, 20, 1),
                          rss = c(100, 20, 200, 30, 900))
  expect_equal(.mod_process_rss(processes, 10), 120 * 1024)
  expect_equal(.mod_process_rss(processes, 10, 20), 350 * 1024)
  expect_equal(.mod_process_rss(processes, 10, c(11, 20, 20)), 350 * 1024)
})

test_that('live parallel workers receive their registered PID accounting set', {
  td <- withr::local_tempdir(); path <- file.path(td, 'workers.mod.db'); .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = '1GB', threads = 1)
  on.exit(disconnect_mod_db(db))
  before <- .mod_resource_config()$worker_pids
  worker <- function(...) {
    cfg <- get('.mod_resource_config', asNamespace('ModSeqR'))()
    stopifnot(Sys.getpid() %in% cfg$worker_pids, length(cfg$worker_pids) >= 2)
    get('.calc_diff_parallel_worker', asNamespace('ModSeqR'))(...)
  }
  environment(worker) <- baseenv()
  error <- tryCatch({
    with_mocked_bindings(.package = 'ModSeqR', .calc_diff_parallel_worker = worker,
      calc_mod_diff(db, input_table = 'p', output_table = 'd', cases = c('A','B'),
        controls = c('C','D'), calc_type = 'log_reg', n_cores = 2))
    NULL
  }, error = identity)
  if (!is.null(error) && grepl('socket|port.*opened', conditionMessage(error))) skip(conditionMessage(error))
  expect_null(error)
  expect_identical(.mod_resource_config()$worker_pids, before)
  if (is.null(error)) expect_equal(DBI::dbGetQuery(.get_con(db), 'SELECT COUNT(*) n FROM d')$n, 15)
})

test_that('finished statistical preparation blocks are skipped after interruption', {
  td <- withr::local_tempdir(); path <- file.path(td, 'blocks.mod.db'); .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = '256MB', threads = 1)
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  invoke <- function() calc_mod_diff(db, input_table = 'p', output_table = 'd',
    cases = c('A', 'B'), controls = c('C', 'D'), calc_type = 'log_reg')
  planner <- .mod_diff_batch_loci; calls <- 0
  with_mocked_bindings(.package = 'ModSeqR', .mod_block_bp = function() 4, {
    expect_error(with_mocked_bindings(.package = 'ModSeqR', .mod_diff_batch_loci = function(...) {
      calls <<- calls + 1
      if (calls == 2) stop('interrupted in the next block')
      planner(...)
    }, invoke()), 'next block')
    completed <- .window_signature(list(chrom = 'chr1', block = 0, complete = TRUE))
    expect_true(completed %in% DBI::dbReadTable(con, '_modseqr_jobs')$unit)
    seen <- character()
    with_mocked_bindings(.package = 'ModSeqR', .mod_diff_batch_loci = function(...) {
      args <- list(...)
      seen <<- c(seen, args$partition %||% args[[7]])
      planner(...)
    }, invoke())
    expect_false(.window_signature(list(chrom = 'chr1', block = 0)) %in% seen)
  })
  expect_equal(DBI::dbGetQuery(con, 'SELECT COUNT(*) n FROM d')$n, 15)
  expect_equal(DBI::dbGetQuery(con, 'SELECT COUNT(DISTINCT (chrom,start,"end")) n FROM d')$n, 15)
  expect_length(grep('^_modseqr_diff_(keys|data)_', DBI::dbListTables(con)), 0)
})
