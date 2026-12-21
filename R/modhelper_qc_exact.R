# Exact all-locus sufficient statistics; only a sample-by-sample state and a
# complete-locus block enter R. State and block completion commit together.
.mod_qc_exact <- function(mod_db, input_table, value, memory_mb = 256, missing = "mean", components = 10) {
  missing <- match.arg(missing, c("mean", "complete"))
  if (length(memory_mb) != 1 || !is.finite(memory_mb) || memory_mb <= 0) stop("memory_mb must be positive.")
  memory_mb <- min(memory_mb, .mod_resource_config()$r_mb)
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  fields <- DBI::dbListFields(con, input_table)
  keys <- intersect(c("chrom", "start", "end", "region_name"), fields)
  .modhelper_check_cols(con, input_table, c("sample_name", value))
  if (!length(keys)) stop("Exact QC needs locus keys.")
  samples <- DBI::dbGetQuery(con, paste("SELECT DISTINCT sample_name::VARCHAR sample_name FROM", qi(input_table), "WHERE sample_name IS NOT NULL ORDER BY sample_name"))$sample_name
  p <- length(samples)
  reserve <- p^2 * 8 * 20
  if (p < 2 || reserve >= memory_mb * 1e6) stop("Too few samples or too little memory for exact QC sample matrices.")
  batch <- .mod_batch_plan("exact_qc", p, 128, 64, reserve, memory_mb)$loci_per_batch
  sig <- .mod_input_signature(con, input_table)
  name <- paste0("cache_qc_exact_", .mod_key(con, list(input_table, sig, value, missing)))
  run <- .mod_start_run(mod_db, "qc-exact", input_table, name, list(value, missing, block_bp = .mod_block_bp()), reuse = TRUE, signature = sig)
  state_table <- if (run$reused) name else run$result_table
  zero <- matrix(0, p, p, dimnames = list(samples, samples))
  state <- if (DBI::dbExistsTable(con, state_table)) {
    unserialize(DBI::dbReadTable(con, state_table)$payload[[1]])
  } else {
    list(n = zero, sx = zero, ss = zero, xy = zero, pcross = zero, psum = rep(0, p), used = 0, loci = 0, imputed = 0, observed = rep(0, p))
  }
  if (!run$reused) {
    on.exit(.mod_fail_run(con, run), add = TRUE)
    block_expr <- if ("start" %in% keys) paste0("FLOOR(start/", .window_num(.mod_block_bp()), ")") else "0"
    chrom_expr <- if ("chrom" %in% keys) "chrom::VARCHAR" else "''"
    parts <- DBI::dbGetQuery(con, paste("SELECT DISTINCT", chrom_expr, "chr,", block_expr, "block FROM", qi(input_table), "ORDER BY chr,block"))
    key_table <- qi(paste0(run$result_table, "_keys"))
    data_table <- qi(paste0(run$result_table, "_data"))
    sample_table <- qi(paste0(run$result_table, "_samples"))
    on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", key_table)), silent = TRUE), add = TRUE)
    on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", data_table)), silent = TRUE), add = TRUE)
    on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", sample_table)), silent = TRUE), add = TRUE)
    DBI::dbWriteTable(con, gsub('"', '', sample_table), data.frame(sample_name = samples, sample_id = seq_along(samples)), overwrite = TRUE)
    keysql <- paste(qi(keys), collapse = ",")
    join <- paste(paste0("s.", qi(keys), " IS NOT DISTINCT FROM k.", qi(keys)), collapse = " AND ")
    for (part in seq_len(nrow(parts))) {
      unit <- as.character(part)
      if (.mod_job_done(con, run$run_id, unit)) next
      range_clause <- if (!"start" %in% keys) "TRUE" else if (is.na(parts$block[part])) "start IS NULL" else paste0(
        "start >= ", .window_num(parts$block[part] * .mod_block_bp()),
        " AND start < ", .window_num((parts$block[part] + 1) * .mod_block_bp()))
      clause <- paste0(
        chrom_expr, " IS NOT DISTINCT FROM ", if (is.na(parts$chr[part])) "NULL" else qs(parts$chr[part]),
        " AND ", range_clause
      )
      src <- paste("SELECT * FROM", qi(input_table), "WHERE", clause)
      DBI::dbExecute(con, paste0("CREATE OR REPLACE TABLE ", key_table, " AS SELECT *,ROW_NUMBER() OVER(ORDER BY ", keysql, ") id FROM (SELECT DISTINCT ", keysql, " FROM (", src, ") s) k"))
      n <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) n FROM", key_table))$n
      cells <- sprintf("SELECT k.id,m.sample_id,AVG(s.%s)::DOUBLE measurement
        FROM (%s) s JOIN %s k ON %s JOIN %s m ON s.sample_name::VARCHAR=m.sample_name
        WHERE isfinite(s.%s) GROUP BY k.id,m.sample_id", qi(value), src, key_table, join, sample_table, qi(value))
      # For large cohorts, aggregate and order the block once on disk, then
      # fetch only numeric cells by a range on id. Small blocks need no staging.
      if (n > batch) DBI::dbExecute(con, paste("CREATE OR REPLACE TABLE", data_table, "AS", cells, "ORDER BY id"))
      for (lo in seq(1, n, by = batch)) {
        .mod_resource_guard()
        hi <- min(n, lo + batch - 1)
        query <- if (n > batch) paste("SELECT * FROM", data_table, "WHERE id BETWEEN", lo, "AND", hi) else cells
        d <- DBI::dbGetQuery(con, query)
        x <- matrix(NA_real_, hi - lo + 1, p)
        if (nrow(d)) x[cbind(d$id - lo + 1, d$sample_id)] <- d$measurement
        observed <- is.finite(x)
        z <- x
        z[!observed] <- 0
        m <- observed * 1
        state$n <- state$n + qc_crossprod_cpp(m)
        state$sx <- state$sx + qc_crossprod_cpp(z, m)
        state$ss <- state$ss + qc_crossprod_cpp(z * z, m)
        state$xy <- state$xy + qc_crossprod_cpp(z)
        state$observed <- state$observed + colSums(observed)
        state$loci <- state$loci + nrow(x)
        keep <- rowSums(observed) >= if (missing == "complete") p else 2
        x <- x[keep, , drop = FALSE]
        if (nrow(x)) {
          absent <- which(is.na(x), arr.ind = TRUE)
          if (nrow(absent)) x[absent] <- rowMeans(x, na.rm = TRUE)[absent[, 1]]
          state$imputed <- state$imputed + nrow(absent)
          state$used <- state$used + nrow(x)
          state$psum <- state$psum + colSums(x)
          state$pcross <- state$pcross + qc_crossprod_cpp(x)
        }
      }
      DBI::dbWithTransaction(con, {
        DBI::dbWriteTable(con, run$result_table, data.frame(payload = I(list(serialize(state, NULL)))), overwrite = TRUE)
        .mod_job_finish(con, run$run_id, unit)
      })
      .mod_batch_completed(run$run_id, unit)
      message("Exact QC: ", part, "/", nrow(parts), " genomic blocks")
    }
    .mod_publish(con, run)
  }
  variance <- state$ss - state$sx^2 / state$n
  correlation <- (state$xy - state$sx * t(state$sx) / state$n) / sqrt(pmax(variance, 0) * pmax(t(variance), 0))
  correlation[state$n < 2 | !is.finite(correlation)] <- NA_real_
  correlation[] <- pmin(1, pmax(-1, correlation))
  dimnames(correlation) <- list(samples, samples)
  pca <- NULL
  if (state$used >= 2 && all(state$observed > 0)) {
    means <- state$psum / state$used
    g <- state$pcross - outer(state$psum, means) - outer(means, state$psum) + state$used * outer(means, means)
    sd <- sqrt(pmax(diag(g) / (state$used - 1), 0))
    sd[sd == 0] <- 1
    g <- g / outer(sd, sd)
    g <- g - outer(rowMeans(g), rep(1, p)) - outer(rep(1, p), colMeans(g)) + mean(g)
    eigen <- eigen((g + t(g)) / 2, symmetric = TRUE)
    values <- pmax(eigen$values, 0)
    k <- min(components, p - 1, state$used)
    scores <- sweep(eigen$vectors[, seq_len(k), drop = FALSE], 2, sqrt(values[seq_len(k)]), "*")
    dimnames(scores) <- list(samples, paste0("PC", seq_len(k)))
    pca <- list(
      x = scores, sdev = sqrt(values[seq_len(min(p, state$used))] / (p - 1)), rotation = NULL,
      normalization = "sample-wise across loci", exact = TRUE
    )
  }
  list(
    correlation = correlation, pca = pca, loci = state$loci, used_loci = state$used, imputed_values = state$imputed,
    missing = missing, table = name, mode = "exact", matrix_backend = qc_matrix_backend_cpp()
  )
}
