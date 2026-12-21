## Empirical-Bayes beta-binomial differential test (calc_type = "eb_beta_bin").
##
## Ports the method used by FerruMod's ModDiff `calc_mod_diff_eb`: estimate each
## locus's beta-binomial dispersion by method-of-moments, SHRINK it toward a
## genome-wide prior (empirical Bayes), then run a beta-binomial GLM
## likelihood-ratio test with the dispersion HELD FIXED at the shrunk value, so
## only the mean coefficients (intercept + group + optional covariates) are
## optimised. Fixing the shrunk dispersion stabilises small-sample inference --
## the failure mode of both `quasi_bin` (noisy phi floored at 1, anti-conservative)
## and the exact `beta_bin` (noisy per-locus phi estimated jointly with the means).
##
## How it fits the bounded scheduler:
##   * Pass 1 -- the whole EB-dispersion layer (per-locus MoM rho, the genome-wide
##     median prior, and the shrinkage) runs in DuckDB SQL (`.eb_shrunk_dispersion`)
##     and is materialised to a run-owned table, so an interrupted run resumes
##     against the same dispersions.
##   * Pass 2 -- the per-locus GLM LRT (`.calc_diff_eb_betabin`) is an ordinary
##     R-backed batch method (see `.diff_r_method`). The input carries the shrunk
##     dispersion in `_rho_shrunk` and covariates in `_cov_<name>` columns; both
##     are excluded from the locus key by `.mod_diff_locus_vars`, so serial and
##     parallel execution use the standard complete-locus batching unchanged.

.EB_COV_PREFIX <- "_cov_"

## Add numeric covariate columns (`_cov_<name>`) to the labelled input. Values
## are inlined as a CASE on sample_name, so the input stays a single SQL query
## (and its fingerprint changes whenever any covariate value changes).
.eb_add_covariates <- function(in_dat, covariates, sample_meta, samples) {
  if (is.null(covariates) || !length(covariates)) return(in_dat)
  if (is.null(sample_meta)) {
    stop("calc_type = 'eb_beta_bin' with covariates requires 'sample_meta' ",
         "(a data.frame with 'sample_name' plus the covariate column(s)).")
  }
  covariates <- as.character(covariates)
  miss <- setdiff(c("sample_name", covariates), colnames(sample_meta))
  if (length(miss)) stop("sample_meta is missing required column(s): ", paste(miss, collapse = ", "), ".")
  meta <- as.data.frame(sample_meta)
  if (anyDuplicated(meta$sample_name)) stop("sample_meta has duplicate sample_name values.")
  absent <- setdiff(samples, meta$sample_name)
  if (length(absent)) stop("sample_meta has no row for sample(s): ", paste(absent, collapse = ", "), ".")
  con <- dbplyr::remote_con(in_dat)
  keep <- meta$sample_name %in% samples
  for (cc in covariates) {
    value <- suppressWarnings(as.numeric(meta[[cc]]))
    if (any(!is.finite(value[keep]))) {
      stop("Covariate '", cc, "' must be numeric and finite for every selected sample.")
    }
    case_sql <- paste0("CASE ", paste0("WHEN sample_name = ", .mod_qs(con, meta$sample_name[keep]),
      " THEN ", format(value[keep], digits = 17, scientific = TRUE), collapse = " "), " END")
    in_dat <- dplyr::mutate(in_dat, !!!stats::setNames(list(dplyr::sql(case_sql)), paste0(.EB_COV_PREFIX, cc)))
  }
  in_dat
}

## --- Pass 1: shrunk dispersion, fully in DuckDB ----------------------------
##
## Per locus, pooling all samples (single shared dispersion, as beta_bin assumes):
##   p_bar  = SUM(mod_counts) / SUM(num_calls)         (pooled fraction)
##   s2     = VAR_SAMP(per-sample fraction)            (between-sample variance)
##   n_bar  = AVG(num_calls)                           (mean depth)
##   v_b    = p_bar (1 - p_bar) / n_bar                (binomial expectation)
##   rho^   = (s2 - v_b) / (p_bar (1 - p_bar) - v_b),  clamped to 0 when s2 <= v_b
## Prior:   rho_prior = median(rho^) over loci with >= 2 samples.
## Shrink:  rho~ = (rho^ * s_count + rho_prior * df_prior) / (s_count + df_prior).
##
## The per-locus table is created as `disp_table` (if it does not already exist,
## so a resumed run reuses it); the returned lazy tbl LEFT JOINs it back onto the
## input. The caller owns and drops the table.
.eb_shrunk_dispersion <- function(in_dat, group_vars, df_prior = 10, disp_table) {
  con       <- dbplyr::remote_con(in_dat)
  qi        <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  src_sql   <- as.character(dbplyr::sql_render(in_dat))
  gvars_sql <- paste(qi(group_vars), collapse = ", ")
  df_prior  <- as.numeric(df_prior)
  if (length(df_prior) != 1 || !is.finite(df_prior) || df_prior < 0) stop("eb_df_prior must be a nonnegative number.")

  if (!DBI::dbExistsTable(con, disp_table)) {
    disp_sql <- glue::glue("
      WITH
      _frac AS (
        SELECT *, mod_counts * 1.0 / num_calls AS _mf
        FROM ({src_sql}) _s
        WHERE num_calls > 0 AND mod_counts IS NOT NULL
      ),
      _perloc AS (
        SELECT
          {gvars_sql},
          COUNT(*)                              AS _s_count,
          SUM(mod_counts) * 1.0 / NULLIF(SUM(num_calls), 0) AS _pbar,
          VAR_SAMP(_mf)                         AS _s2,
          AVG(num_calls * 1.0)                  AS _nbar
        FROM _frac
        GROUP BY {gvars_sql}
      ),
      _disp AS (
        SELECT *, _pbar * (1.0 - _pbar) / NULLIF(_nbar, 0) AS _vb
        FROM _perloc
      ),
      _rho AS (
        SELECT *,
          CASE
            WHEN _pbar IS NULL OR _pbar <= 0 OR _pbar >= 1 OR _s2 IS NULL THEN 0.0
            WHEN _s2 > _vb AND (_pbar * (1.0 - _pbar) - _vb) > 0
              THEN (_s2 - _vb) / (_pbar * (1.0 - _pbar) - _vb)
            ELSE 0.0
          END AS raw_rho
        FROM _disp
      ),
      _med AS (
        SELECT MEDIAN(raw_rho) AS rho_prior FROM _rho WHERE _s_count >= 2
      )
      SELECT
        {gvars_sql},
        r._s_count AS num_samples_total,
        r.raw_rho,
        m.rho_prior,
        (r.raw_rho * r._s_count + m.rho_prior * {df_prior})
          / (r._s_count + {df_prior}) AS _rho_shrunk
      FROM _rho r CROSS JOIN _med m
    ")
    # A keyed lookup: row order is irrelevant, so let the hash aggregate spill
    # freely instead of buffering to preserve insertion order.
    prev_pio <- tryCatch(
      DBI::dbGetQuery(con, "SELECT current_setting('preserve_insertion_order') AS v")$v,
      error = function(e) NA)
    DBI::dbExecute(con, "SET preserve_insertion_order=false")
    on.exit(if (!is.na(prev_pio)) try(DBI::dbExecute(con, sprintf(
      "SET preserve_insertion_order=%s", prev_pio)), silent = TRUE), add = TRUE)
    DBI::dbExecute(con, sprintf("CREATE TABLE %s AS %s", qi(disp_table), disp_sql))
  }

  dplyr::tbl(con, dplyr::sql(glue::glue("
    SELECT _s.*, _d._rho_shrunk
    FROM ({src_sql}) _s
    LEFT JOIN {qi(disp_table)} _d USING ({gvars_sql})
  ")))
}

# ===========================================================================
# Pass 2: beta-binomial GLM with FIXED dispersion
# ===========================================================================
# The dispersion `rho` (intra-class correlation) is supplied FIXED at the
# empirical-Bayes shrunk value and only the mean coefficients of a logit-link
# GLM are optimised: logit(mu_i) = X_i^T beta, with per-sample
#   alpha_i = mu_i (1 - rho) / rho,   beta_i = (1 - mu_i)(1 - rho) / rho.

# Fixed-rho beta-binomial log-likelihood for a GLM mean (vectorised over samples)
.bb_loglik_glm <- function(x, n, coef, X, rho) {
  eta <- as.numeric(X %*% coef)
  mu  <- stats::plogis(eta)
  mu  <- pmax(pmin(mu, 1 - 1e-9), 1e-9)
  rho <- min(max(rho, 1e-6), 1 - 1e-6)
  a <- mu * (1 - rho) / rho
  b <- (1 - mu) * (1 - rho) / rho
  sum(lchoose(n, x) + lbeta(x + a, n - x + b) - lbeta(a, b))
}

# Coefficients are box-constrained to +/-15 (logit scale). .bb_loglik_glm clamps
# mu, so the likelihood is flat once a fitted mu saturates; an unbounded optimiser
# can "converge" on that plateau at a garbage coefficient and, for the nested
# null, inflate the LRT to spurious p ~ 1e-200. +/-15 keeps mu inside
# (3e-7, 1-3e-7), clear of the clamp.
.BB_COEF_BOUND <- 15

# Fit the GLM coefficients with rho held fixed: warm start from a weighted
# binomial GLM, then refine under the beta-binomial likelihood with L-BFGS-B.
.bb_fit_glm <- function(x, n, X, rho) {
  np <- ncol(X)
  lo <- rep(-.BB_COEF_BOUND, np); hi <- rep(.BB_COEF_BOUND, np)
  start <- tryCatch({
    fit0 <- suppressWarnings(stats::glm.fit(X, x / pmax(n, 1), weights = pmax(n, 1),
                                            family = stats::binomial()))
    cf <- fit0$coefficients
    cf[!is.finite(cf)] <- 0
    cf
  }, error = function(e) rep(0, np))
  start <- pmin(pmax(start, lo), hi)
  neg_ll <- function(par) -.bb_loglik_glm(x, n, par, X, rho)
  fit <- tryCatch(
    stats::optim(start, neg_ll, method = "L-BFGS-B", lower = lo, upper = hi),
    error = function(e) tryCatch(
      stats::optim(start, neg_ll, method = "Nelder-Mead"),
      error = function(e2) list(par = start, value = neg_ll(start), convergence = 1)))
  # Never report a fit worse than the warm start.
  start_nll <- neg_ll(start)
  if (!is.finite(fit$value) || fit$value > start_nll) {
    fit$par <- start; fit$value <- start_nll
  }
  list(coef = fit$par, loglik = -fit$value, convergence = fit$convergence)
}

# LRT for the group effect at one locus, dispersion fixed at `rho`. `grp` is a
# 0/1 case indicator; `covmat` is a (samples x covariates) matrix or NULL.
# Full model = intercept + group + covariates; the null drops group.
.eb_bb_lrt <- function(x, n, grp, covmat, rho) {
  cov_ok <- if (is.null(covmat)) rep(TRUE, length(x)) else rowSums(!is.finite(covmat)) == 0
  ok <- is.finite(x) & is.finite(n) & n > 0 & is.finite(grp) & cov_ok
  na_out <- list(p_val = NA_real_, coef_group = NA_real_)
  if (sum(ok) < 3) return(na_out)
  grp_ok <- grp[ok]
  if (length(unique(grp_ok)) < 2) return(na_out)
  if (is.na(rho) || rho <= 0 || rho >= 1) return(na_out)
  x_ok <- x[ok]; n_ok <- n[ok]
  cov_ok_mat <- if (is.null(covmat)) NULL else covmat[ok, , drop = FALSE]
  X_null <- cbind(1, cov_ok_mat)
  X_full <- cbind(1, grp_ok, cov_ok_mat)
  if (nrow(X_full) <= ncol(X_full)) return(na_out)
  null_fit <- .bb_fit_glm(x_ok, n_ok, X_null, rho)
  full_fit <- .bb_fit_glm(x_ok, n_ok, X_full, rho)
  lr <- max(2 * (full_fit$loglik - null_fit$loglik), 0)
  list(p_val = stats::pchisq(lr, df = 1, lower.tail = FALSE),
       coef_group = unname(full_fit$coef[2]))
}

# Per-batch entry point, called by the bounded scheduler with a complete-locus
# batch. Output has the same per-group summary columns as the other R-backed
# methods, plus overdispersion (the shrunk rho) and coef_group.
.calc_diff_eb_betabin <- function(in_dat, group_vars) {
  covariate_cols <- grep(paste0("^", .EB_COV_PREFIX), colnames(in_dat), value = TRUE)
  needed <- c(group_vars, "sample_name", "exp_group", "num_calls", "mod_counts",
              "_rho_shrunk", covariate_cols)
  dat <- dplyr::collect(dplyr::select(in_dat, dplyr::any_of(needed)))
  if (nrow(dat) == 0) return(data.frame())

  frac <- function(x, n) mean(x / pmax(n, 1), na.rm = TRUE)
  dat |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) |>
    dplyr::summarise(
      num_samples_case    = sum(exp_group == "case"),
      num_samples_control = sum(exp_group == "control"),
      num_calls_case      = sum(num_calls[exp_group == "case"],    na.rm = TRUE),
      num_calls_control   = sum(num_calls[exp_group == "control"], na.rm = TRUE),
      mod_counts_case     = sum(mod_counts[exp_group == "case"],    na.rm = TRUE),
      mod_counts_control  = sum(mod_counts[exp_group == "control"], na.rm = TRUE),
      mod_frac_case       = frac(mod_counts[exp_group == "case"], num_calls[exp_group == "case"]),
      mod_frac_control    = frac(mod_counts[exp_group == "control"], num_calls[exp_group == "control"]),
      meth_diff           = mod_frac_case - mod_frac_control,
      {
        covmat <- if (length(covariate_cols)) as.matrix(dplyr::pick(dplyr::all_of(covariate_cols))) else NULL
        rho <- `_rho_shrunk`[1]
        res <- .eb_bb_lrt(mod_counts, num_calls, as.integer(exp_group == "case"), covmat, rho)
        data.frame(overdispersion = rho, coef_group = res$coef_group, p_val = res$p_val)
      },
      .groups = "drop"
    ) |>
    as.data.frame()
}
