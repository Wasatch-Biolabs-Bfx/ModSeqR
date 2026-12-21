# Collapse only after sample/site/group coverage filters. These summaries retain
# the exact sufficient statistics and reporting conventions of each method.
.mod_assign_groups <- function(input, cases, controls) {
  con <- dbplyr::remote_con(input)
  cases <- unique(as.character(cases[!is.na(cases)]))
  controls <- setdiff(unique(as.character(controls[!is.na(controls)])), cases)
  samples <- c(cases, controls)
  groups <- c(rep("case", length(cases)), rep("control", length(controls)))
  src <- as.character(dbplyr::sql_render(input))
  if (!length(samples)) return(dplyr::tbl(con, dplyr::sql(paste0(
    "SELECT s.*,NULL::VARCHAR exp_group FROM (", src, ") s WHERE FALSE"))))
  values <- paste0("(", .mod_qs(con, samples), ",", .mod_qs(con, groups), ")", collapse = ",")
  # A small relation enables a hash join instead of a CASE/IN expression that
  # DuckDB can push into a row-by-row filter with hundreds of string checks.
  dplyr::tbl(con, dplyr::sql(paste0("SELECT s.*,g.exp_group FROM (", src,
    ") s INNER JOIN (VALUES ", values, ") g(sample_name,exp_group) ON s.sample_name=g.sample_name")))
}

.mod_pooled_kind <- function(kind) kind %in% c("log_reg", "fast_fisher", "r_fisher", "prop_z")
.mod_diff_locus_vars <- function(input) {
  # eb_beta_bin carries its shrunk dispersion and _cov_* covariates per sample row;
  # neither is part of the genomic locus identity.
  cols <- colnames(input)
  setdiff(cols[!startsWith(cols, "_cov_")], c("sample_name", "exp_group", "num_calls", "mod_counts", "num_sites",
    "num_samples_case", "num_samples_control", "num_calls_case", "num_calls_control",
    "mod_counts_case", "mod_counts_control", "mod_frac_case", "mod_frac_control",
    "invalid_counts", "_var_case", "_var_control", "_rho_shrunk"))
}
.mod_pooled_prepare <- function(input, keys, kind) {
  if ("num_samples_case" %in% colnames(input)) return(input)
  switch(kind,
    log_reg = .mod_prepare_logreg(input, keys),
    fast_fisher = .mod_prepare_fisher(input, keys),
    r_fisher = .mod_prepare_fisher(input, keys),
    prop_z = {
      con <- dbplyr::remote_con(input)
      src <- as.character(dbplyr::sql_render(input))
      qi <- function(x) .mod_qi(con, x)
      join <- paste(paste0("k.", qi(keys), " IS NOT DISTINCT FROM l.", qi(keys)), collapse = " AND ")
      # Retain empty/invalid loci in the stable checkpoint numbering; the
      # existing final sample-count filter removes their NULL group results.
      dplyr::tbl(con, dplyr::sql(paste0("WITH ", .frac_grp_ctes(src, .qi_fun(con)(keys)),
        " SELECT k.*,l.* EXCLUDE (", paste(qi(keys), collapse = ","), ") FROM (SELECT DISTINCT ",
        paste(qi(keys), collapse = ","), " FROM (", src, ") s) k LEFT JOIN _locus l ON ", join)))
    }, stop("Unknown pooled method: ", kind))
}

.mod_prepare_fisher <- function(in_dat, group_vars) {
  con <- dbplyr::remote_con(in_dat)

  qi <- function(nms) {
    paste(
      vapply(nms, function(nm) as.character(DBI::dbQuoteIdentifier(con, nm)), character(1)),
      collapse = ", "
    )
  }
  gvars_sql <- qi(group_vars)
  src_sql <- as.character(dbplyr::sql_render(in_dat))

  agg_sql <- sprintf(
    "
    SELECT %s,
      COUNT(DISTINCT CASE WHEN exp_group = 'case'    THEN sample_name END) AS num_samples_case,
      COUNT(DISTINCT CASE WHEN exp_group = 'control' THEN sample_name END) AS num_samples_control,
      SUM(CASE WHEN exp_group = 'case'    THEN num_calls                   ELSE 0 END) AS num_calls_case,
      SUM(CASE WHEN exp_group = 'control' THEN num_calls                   ELSE 0 END) AS num_calls_control,
      SUM(CASE WHEN exp_group = 'case'    THEN CAST(mod_counts AS DOUBLE)  ELSE 0 END) AS mod_counts_case,
      SUM(CASE WHEN exp_group = 'control' THEN CAST(mod_counts AS DOUBLE)  ELSE 0 END) AS mod_counts_control
    FROM (%s) _src
    GROUP BY %s",
    gvars_sql, src_sql, gvars_sql
  )

  dplyr::tbl(con, dplyr::sql(agg_sql))
}

.mod_prepare_logreg <- function(in_dat, group_vars) {
  con <- dbplyr::remote_con(in_dat)
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  src <- as.character(dbplyr::sql_render(in_dat))
  dplyr::tbl(con, dplyr::sql(sprintf(
    "SELECT %s,
    COUNT(*) FILTER (WHERE exp_group = 'case') AS num_samples_case,
    COUNT(*) FILTER (WHERE exp_group = 'control') AS num_samples_control,
    COALESCE(SUM(num_calls) FILTER (WHERE exp_group = 'case'), 0)::DOUBLE AS num_calls_case,
    COALESCE(SUM(num_calls) FILTER (WHERE exp_group = 'control'), 0)::DOUBLE AS num_calls_control,
    COALESCE(SUM(mod_counts) FILTER (WHERE exp_group = 'case'), 0)::DOUBLE AS mod_counts_case,
    COALESCE(SUM(mod_counts) FILTER (WHERE exp_group = 'control'), 0)::DOUBLE AS mod_counts_control,
    AVG(mod_counts / GREATEST(num_calls, 1)) FILTER (WHERE exp_group = 'case') AS mod_frac_case,
    AVG(mod_counts / GREATEST(num_calls, 1)) FILTER (WHERE exp_group = 'control') AS mod_frac_control,
    COUNT(*) FILTER (WHERE num_calls IS NULL OR mod_counts IS NULL OR
      NOT isfinite(num_calls) OR NOT isfinite(mod_counts) OR num_calls < 0 OR
      mod_counts < 0 OR mod_counts > num_calls) AS invalid_counts
    FROM (%s) s GROUP BY %s", paste(qi(group_vars), collapse = ", "), src,
    paste(qi(group_vars), collapse = ", ")
  )))
}
