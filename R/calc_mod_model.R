#' Fit covariate, subject-aware or empirical-Bayes differential models
#' @param mod_db A mod_db object.
#' @param cases,controls Disjoint sample names defining exp_group (control reference).
#' @param metadata Data frame or database table with one row per sample_name and
#'   the design covariates. NULL creates a sample-only table.
#' @param design One-sided fixed-effect formula, default ~exp_group.
#' @param contrast Coefficient name or named numeric linear contrast on design columns.
#' @param subject Optional metadata column identifying biological subjects.
#' @param subject_effect Fixed subject effects or random intercepts. Fixed effects
#'   require a full-rank design; random intercepts use glmmTMB.
#' @param family binomial, betabinomial, or ebayes (moderated linear model of log2 odds).
#' @param input_table Position/window/region counts.
#' @param output_table Named result destination.
#' @param mod_type Modification count label.
#' @param min_samples Minimum covered samples in each group.
#' @param loci_per_batch Maximum complete loci per fit batch.
#' @param n_cores Requested PSOCK workers, limited by the shared resource allowance.
#' @param resume,reuse,overwrite Recovery, validated reuse and replacement controls.
#' @param prior_count Positive pseudocount for empirical-Bayes log2 odds, default 0.5.
#' @details Models execute in bounded, checkpointed complete-locus batches.
#' Binomial GLMs use stats::glm; beta-binomial and random-intercept models use
#' glmmTMB (an optional dependency). Wald contrasts test fixed effects; singular,
#' nonconverged, separated and non-estimable fits are marked with missing p-values.
#' Subject random effects do not share dispersion estimates across loci.
#'
#' The ebayes mode is a separate, unweighted linear model of
#' log2((modified+prior_count)/(unmodified+prior_count)). It estimates one common
#' inverse-chi-square variance prior from all usable loci, using streamed moments,
#' then moderates variances and computes t tests in a second checkpointed pass.
#' This is the classic non-robust, non-trend limma-style variance moderation; it
#' does not moderate beta-binomial dispersion or model coverage-dependent precision.
#' Fixed subject effects are supported in this mode; random subject effects are not.
#' Small-cohort Wald and empirical-Bayes calibration needs validation for each design.
#' @return Invisibly mod_db, with named model results and a bounded preview.
#' @export
calc_mod_model <- function(
  mod_db, cases, controls, metadata = NULL, design = ~exp_group,
  contrast = "exp_groupcase", subject = NULL, subject_effect = c("fixed", "random"),
  family = c("binomial", "betabinomial", "ebayes"), input_table = "positions", output_table = "mod_model",
  mod_type = "mh", min_samples = 2, loci_per_batch = 100, resume = TRUE, reuse = TRUE, overwrite = TRUE, prior_count = .5, n_cores = 1
) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  family <- match.arg(family)
  subject_effect <- match.arg(subject_effect)
  samples <- c(controls, cases)
  if (!length(cases) || !length(controls) || anyNA(samples) || anyDuplicated(samples)) stop("Case and control samples must be nonempty and disjoint.")
  metadata_table <- if (is.character(metadata) && length(metadata) == 1) metadata else NULL
  if (!is.null(metadata_table)) {
    .modhelper_check_cols(con, metadata_table, "sample_name")
    # Fetch only cohort metadata, not an arbitrarily large annotation table.
    metadata <- DBI::dbGetQuery(con, paste0("SELECT * FROM ", .mod_qi(con, metadata_table), " WHERE sample_name IN (", paste(.mod_qs(con, samples), collapse = ","), ")"))
  }
  if (is.null(metadata)) metadata <- data.frame(sample_name = samples)
  if (!is.data.frame(metadata) || !"sample_name" %in% names(metadata) || anyDuplicated(metadata$sample_name) || anyNA(metadata$sample_name)) stop("Metadata needs one row per sample_name.")
  if (!all(samples %in% metadata$sample_name)) stop("Metadata missing selected samples.")
  metadata <- metadata[match(samples, metadata$sample_name), , drop = FALSE]
  metadata$exp_group <- factor(ifelse(metadata$sample_name %in% cases, "case", "control"), levels = c("control", "case"))
  if (!inherits(design, "formula") || length(design) != 2) stop("design must be a one-sided fixed-effect formula.")
  required <- all.vars(design)
  if (!is.null(subject)) required <- union(required, subject)
  if (!all(required %in% names(metadata))) stop("Design/subject columns missing from metadata.")
  if (anyNA(metadata[, required, drop = FALSE])) stop("Design/subject metadata cannot be missing.")
  for (k in required) if (is.character(metadata[[k]])) metadata[[k]] <- factor(metadata[[k]])
  if (!is.null(subject)) {
    if (length(subject) != 1) stop("Choose one subject identifier column.")
    metadata$.subject <- factor(metadata[[subject]])
    if (subject_effect == "fixed") design <- stats::update.formula(design, ~ . + .subject)
    if (subject_effect == "random" && family == "ebayes") stop("Empirical Bayes supports fixed subject effects; use a count family for random intercepts.")
  }
  x <- stats::model.matrix(design, metadata)
  if (qr(x)$rank < ncol(x)) stop("Design is rank deficient; group and covariate/subject effects are confounded.")
  cvec <- setNames(numeric(ncol(x)), colnames(x))
  if (is.character(contrast) && length(contrast) == 1 && contrast %in% names(cvec)) {
    cvec[contrast] <- 1
  } else {
    if (!is.numeric(contrast) || is.null(names(contrast)) || !all(names(contrast) %in% names(cvec)) || any(!is.finite(contrast))) stop("contrast must name a coefficient or provide named numeric design weights.")
    cvec[names(contrast)] <- contrast
  }
  if (!any(cvec != 0)) stop("The contrast cannot be zero.")
  use_tmb <- family == "betabinomial" || (!is.null(subject) && subject_effect == "random")
  if (use_tmb && !requireNamespace("glmmTMB", quietly = TRUE)) stop("Install glmmTMB for beta-binomial covariates or random subject effects.")
  if (length(prior_count) != 1 || !is.finite(prior_count) || prior_count <= 0) stop("prior_count must be positive.")
  min_samples <- .window_integer(min_samples, "min_samples")
  if (!is.null(loci_per_batch)) loci_per_batch <- .window_integer(loci_per_batch, "loci_per_batch")
  .modhelper_check_cols(con, input_table, c("sample_name", "chrom", "start", "end", "num_calls", paste0(mod_type, "_counts")))
  dat <- .build_diff_in_dat(con, input_table, paste0(mod_type, "_counts"), cases, controls, NULL)
  present <- dplyr::pull(dplyr::distinct(dat, sample_name), sample_name)
  if (!all(samples %in% present)) stop("Selected samples absent from input counts.")
  n_cores <- .window_integer(n_cores, "n_cores", 1024)
  spec <- list(metadata = metadata, x = x, contrast = cvec, family = family, use_tmb = use_tmb, random = !is.null(subject) && subject_effect == "random", prior_count = prior_count, min_samples = min_samples)
  params <- list(execution = if (n_cores > 1) "parallel" else "serial", metadata = metadata, design = paste(deparse(design), collapse = ""), contrast = cvec, family = family, subject = subject, subject_effect = subject_effect, prior_count = prior_count, min_samples = min_samples, loci_per_batch = loci_per_batch, block_bp = .mod_block_bp(), buffer = .mod_buffer_rows())
  run <- .mod_start_run(mod_db, "model", input_table, output_table, params, resume, reuse, overwrite)
  if (run$reused) {
    return(.mod_result(mod_db, output_table))
  }
  on.exit(.mod_fail_run(con, run), add = TRUE)
  .mod_register_dependencies(con, run$run_id, c(input_table, metadata_table))
  if (run$phase == "compute") {
    if (n_cores > 1) {
      .calc_diff_stream_parallel(mod_db, input_table, paste0(mod_type, "_counts"), cases, controls,
        NULL, NULL, NULL, con, run$result_table, mod_type, "model", n_cores, loci_per_batch,
        checkpoint = run, model_spec = spec
      )
    } else {
      .calc_diff_stream_by_chrom(dat, con, run$result_table, mod_type, function(d, gv) .mod_model_batch(d, gv, spec), loci_per_batch, checkpoint = run$run_id)
    }
    if (family == "ebayes") .mod_moderate_variance(con, run$result_table, run)
    DBI::dbWithTransaction(con, {
      .mod_adjust_bh(con, run$result_table)
      DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET phase='ready' WHERE run_id=", .mod_qs(con, run$run_id)))
    })
    .mod_batch_completed(run$run_id, "ready")
  }
  .mod_publish(con, run)
  mod_db$current_table <- output_table
  mod_db$last_result <- DBI::dbGetQuery(con, paste("SELECT * FROM", .mod_qi(con, output_table), "LIMIT 6"))
  invisible(mod_db)
}
.mod_model_batch <- function(input, keys, spec) {
  d <- as.data.frame(dplyr::collect(input))
  if (!nrow(d)) {
    return(data.frame())
  }
  # Aggregate duplicate sample-locus cells before interpreting samples as replicates.
  d <- stats::aggregate(d[c("mod_counts", "num_calls")], d[c(keys, "sample_name", "exp_group")], sum, na.rm = FALSE)
  groups <- split(seq_len(nrow(d)), interaction(d[keys], drop = TRUE, lex.order = TRUE))
  rows <- lapply(groups, function(idx) {
    z <- d[idx, , drop = FALSE]
    base <- z[1, keys, drop = FALSE]
    good <- is.finite(z$num_calls) & is.finite(z$mod_counts) & z$num_calls > 0
    invalid <- any(!is.finite(z$num_calls) | !is.finite(z$mod_counts) | z$num_calls < 0 | z$mod_counts < 0 | z$mod_counts > z$num_calls | z$num_calls != floor(z$num_calls) | z$mod_counts != floor(z$mod_counts))
    z <- z[good, , drop = FALSE]
    for (group in c("case", "control")) {
      zz <- z[z$exp_group == group, , drop = FALSE]
      base[[paste0("num_samples_", group)]] <- nrow(zz)
      base[[paste0("num_calls_", group)]] <- sum(zz$num_calls)
      base[[paste0("mod_counts_", group)]] <- sum(zz$mod_counts)
      base[[paste0("mod_frac_", group)]] <- if (nrow(zz)) mean(zz$mod_counts / zz$num_calls) else NA_real_
    }
    base$meth_diff <- base$mod_frac_case - base$mod_frac_control
    result <- list(estimate = NA_real_, standard_error = NA_real_, p_val = NA_real_, fit_status = "ok", fit_message = "", residual_variance = NA_real_, residual_df = NA_real_, unscaled_se = NA_real_, log_variance_adjusted = NA_real_, sampling_log_variance = NA_real_, dispersion = NA_real_)
    fail <- function(status) {
      result$fit_status <- status
      cbind(base, as.data.frame(result))
    }
    if (invalid) {
      return(fail("invalid_counts"))
    }
    if (min(base$num_samples_case, base$num_samples_control) < spec$min_samples) {
      return(fail("missing_group"))
    }
    indices <- match(z$sample_name, spec$metadata$sample_name)
    x <- spec$x[indices, , drop = FALSE]
    if (nrow(x) <= ncol(x) || qr(x)$rank < ncol(x)) {
      return(fail("rank_deficient"))
    }
    if (all(z$mod_counts == 0) || all(z$mod_counts == z$num_calls)) {
      return(fail("constant"))
    }
    md <- spec$metadata[indices, , drop = FALSE]
    md$.modified <- z$mod_counts
    md$.unmodified <- z$num_calls - z$mod_counts
    if (spec$family == "ebayes") {
      y <- log2((md$.modified + spec$prior_count) / (md$.unmodified + spec$prior_count))
      fit <- stats::lm.fit(x, y)
      df <- nrow(x) - fit$rank
      s2 <- sum(fit$residuals^2) / df
      result$estimate <- sum(spec$contrast * fit$coefficients)
      result$unscaled_se <- sqrt(drop(t(spec$contrast) %*% solve(crossprod(x), spec$contrast)))
      result$residual_variance <- s2
      result$residual_df <- df
      result$log_variance_adjusted <- log(max(s2, 1e-12)) - digamma(df / 2) + log(df / 2)
      result$sampling_log_variance <- trigamma(df / 2)
      return(cbind(base, as.data.frame(result)))
    }
    # Freeze design bases across loci (especially polynomial/spline terms).
    design_names <- paste0(".x", seq_len(ncol(x)))
    for (j in seq_len(ncol(x))) md[[design_names[j]]] <- x[, j]
    formula <- stats::as.formula(paste("cbind(.modified,.unmodified) ~ 0 +", paste(design_names, collapse = " + ")))
    if (spec$random) formula <- stats::update.formula(formula, ~ . + (1 | .subject))
    warnings <- character()
    fit <- tryCatch(withCallingHandlers(
      {
        if (spec$use_tmb) {
          glmmTMB::glmmTMB(formula, data = md, family = if (spec$family == "betabinomial") glmmTMB::betabinomial() else stats::binomial())
        } else {
          stats::glm(formula, data = md, family = stats::binomial())
        }
      },
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ), error = function(e) {
      result$fit_message <<- conditionMessage(e)
      NULL
    })
    if (is.null(fit)) {
      return(fail("fit_error"))
    }
    result$fit_message <- paste(warnings, collapse = "; ")
    if (spec$use_tmb) {
      if (fit$fit$convergence != 0 || !isTRUE(fit$sdr$pdHess)) {
        return(fail("nonconverged"))
      }
      beta <- glmmTMB::fixef(fit)$cond
      v <- stats::vcov(fit)$cond
      if (spec$random && any(vapply(glmmTMB::VarCorr(fit)$cond, function(a) any(attr(a, "stddev") < 1e-5), logical(1)))) {
        return(fail("singular"))
      }
      if (spec$family == "betabinomial") result$dispersion <- 1 / (1 + stats::sigma(fit))
    } else {
      if (!isTRUE(fit$converged)) {
        return(fail("nonconverged"))
      }
      if (any(grepl("0 or 1|separat", warnings))) {
        return(fail("separation"))
      }
      beta <- stats::coef(fit)
      v <- stats::vcov(fit)
    }
    if (length(warnings)) {
      return(fail("fit_warning"))
    }
    if (!all(design_names %in% names(beta))) {
      return(fail("rank_deficient"))
    }
    beta <- beta[design_names]
    v <- v[design_names, design_names, drop = FALSE]
    result$estimate <- sum(spec$contrast * beta)
    result$standard_error <- sqrt(drop(t(spec$contrast) %*% v %*% spec$contrast))
    if (!is.finite(result$estimate) || !is.finite(result$standard_error) || result$standard_error <= 0) {
      return(fail("non_estimable"))
    }
    result$p_val <- stats::pchisq((result$estimate / result$standard_error)^2, 1, lower.tail = FALSE)
    cbind(base, as.data.frame(result))
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Classic inverse-chi-square prior estimated from narrow sufficient statistics.
.mod_moderate_variance <- function(con, table, run = NULL) {
  qi <- .mod_qi(con, table)
  moments <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) n,AVG(log_variance_adjusted) mean_log,VAR_SAMP(log_variance_adjusted)-AVG(sampling_log_variance) excess,AVG(GREATEST(residual_variance,1e-12)) mean_variance,SUM(residual_df) total_df FROM", qi, "WHERE fit_status='ok'"))
  if (moments$n < 3) stop("Empirical Bayes needs at least three estimable loci.")
  if (is.finite(moments$excess) && moments$excess > 0) {
    inverse <- stats::uniroot(function(logdf) trigamma(exp(logdf) / 2) - moments$excess, c(-30, 40), tol = 1e-12)$root
    prior_df <- exp(inverse)
    prior_variance <- exp(moments$mean_log + digamma(prior_df / 2) - log(prior_df / 2))
  } else {
    prior_df <- Inf
    prior_variance <- moments$mean_variance
  }
  DBI::dbExecute(con, paste("ALTER TABLE", qi, "ADD COLUMN IF NOT EXISTS prior_df DOUBLE"))
  DBI::dbExecute(con, paste("ALTER TABLE", qi, "ADD COLUMN IF NOT EXISTS prior_variance DOUBLE"))
  DBI::dbExecute(con, paste("ALTER TABLE", qi, "ADD COLUMN IF NOT EXISTS posterior_variance DOUBLE"))
  df_sql <- if (is.finite(prior_df)) .window_num(prior_df) else "'Infinity'::DOUBLE"
  DBI::dbExecute(con, paste0("UPDATE ", qi, " SET prior_df=", df_sql, ",prior_variance=", .window_num(prior_variance), ",posterior_variance=", if (is.finite(prior_df)) paste0("(residual_df*residual_variance+", .window_num(prior_df * prior_variance), ")/(residual_df+", df_sql, ")") else .window_num(prior_variance), " WHERE fit_status='ok'"))
  # Student t tails are evaluated in bounded batches in R, after the global prior.
  keys <- intersect(c("chrom", "start", "end", "region_name"), DBI::dbListFields(con, table))
  idtable <- paste0(table, "_eb_ids")
  idq <- .mod_qi(con, idtable)
  on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", idq)), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, paste("CREATE OR REPLACE TABLE", idq, "AS SELECT", paste(.mod_qi(con, keys), collapse = ","), ",estimate,unscaled_se,posterior_variance,residual_df,ROW_NUMBER() OVER(ORDER BY ", paste(.mod_qi(con, keys), collapse = ","), ") id FROM", qi, "WHERE fit_status='ok'"))
  for (lo in seq(1, moments$n, by = min(10000, .mod_buffer_rows()))) {
    unit <- paste0("ebayes-", lo)
    if (!is.null(run) && .mod_job_done(con, run$run_id, unit)) next
    .mod_resource_guard()
    d <- DBI::dbGetQuery(con, paste("SELECT * FROM", idq, "WHERE id>=", lo, "AND id<", lo + min(10000, .mod_buffer_rows())))
    d$standard_error <- d$unscaled_se * sqrt(d$posterior_variance)
    d$p_val <- 2 * stats::pt(-abs(d$estimate / d$standard_error), df = pmin(d$residual_df + prior_df, moments$total_df))
    d$p_val[!is.finite(d$p_val)] <- NA_real_
    upd <- paste0(table, "_eb_update")
    DBI::dbWriteTable(con, upd, d, overwrite = TRUE, temporary = TRUE)
    predicate <- paste(paste0("r.", .mod_qi(con, keys), " IS NOT DISTINCT FROM u.", .mod_qi(con, keys)), collapse = " AND ")
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, paste("UPDATE", qi, "r SET standard_error=u.standard_error,p_val=u.p_val FROM", .mod_qi(con, upd), "u WHERE", predicate))
      if (!is.null(run)) .mod_job_finish(con, run$run_id, unit)
    })
    if (!is.null(run)) .mod_batch_completed(run$run_id, unit)
    DBI::dbRemoveTable(con, upd)
  }
}
