#' Calculate Differential Methylation
#'
#' This function calculates differential methylation between specified case and control groups using various statistical methods.
#' The results are stored in a DuckDB database for further analysis.
#'
#' @param mod_db A list containing the database file path. This should be a valid "mod_db" class object.
#' @param input_table A string representing the name of the table in the database from which to pull
#'   the data. Default is \code{"positions"}. Required columns: \code{sample_name}, \code{chrom},
#'   \code{start}, \code{end}.
#' @param output_table Destination table name for results. If NULL, defaults to \code{paste0("mod_diff_", input_table)}.
#' @param cases A character vector containing the sample names for the case group.
#' @param controls A character vector containing the sample names for the control group.
#' @param mod_type A string indicating the type of modification to analyze.
#' Default is "mh" for methylation/hydroxymethylation. Other codes include
#'   "a" for 6mA, "17596" for inosine, and "17802" for pseudouridine.
#'   Bare numeric codes are automatically prefixed with "m_".
#' @param calc_type A string specifying the statistical method to use.
#'   Options: \code{"wilcox"}, \code{"beta_bin"}, \code{"fast_fisher"}, \code{"r_fisher"},
#'   \code{"log_reg"}, \code{"welch_t"}, \code{"prop_z"}, \code{"quasi_bin"},
#'   \code{"eb_beta_bin"}.
#'   Default is \code{NULL}, in which case:
#'   \itemize{
#'     \item \code{"wilcox"} if both groups have >= 5 samples
#'     \item \code{"fast_fisher"} if either group has fewer than 5 samples
#'   }
#'   \strong{Fully in DuckDB} (closed form, no R, ignore \code{n_cores}):
#'   \code{"wilcox"} (rank-sum), \code{"welch_t"} (per-sample Welch t-test),
#'   \code{"prop_z"} (pooled two-proportion z / chi-square), and \code{"quasi_bin"}
#'   (overdispersion-corrected proportion test that approximates \code{beta_bin}).
#'   \strong{R-backed} (per-locus statistics in R, processed one chromosome at a
#'   time and optionally parallelised with \code{n_cores}): \code{"fast_fisher"},
#'   \code{"r_fisher"}, \code{"log_reg"}, \code{"beta_bin"}
#'   (beta-binomial likelihood-ratio test), and \code{"eb_beta_bin"}
#'   (empirical-Bayes beta-binomial). Numerical input is bounded by
#'   loci_per_batch and cohort size.
#'
#'   \code{"eb_beta_bin"} is a \strong{hybrid}: the per-locus dispersion is estimated
#'   by method-of-moments, shrunk toward the genome-wide median (empirical Bayes), and
#'   computed entirely in DuckDB SQL; the likelihood-ratio test then runs a
#'   logit-link beta-binomial GLM per locus in R with the dispersion \emph{held fixed}
#'   at the shrunk value (only the mean coefficients are optimised). This stabilises
#'   small-sample inference relative to \code{"quasi_bin"} (noisy dispersion floored at
#'   1) and \code{"beta_bin"} (dispersion estimated freely per locus), and supports
#'   covariate adjustment via \code{covariates} / \code{sample_meta}.
#' @param min_sites Minimum number of distinct modification sites (e.g., CpGs)
#'   required per sample within a window. Windows where any sample has fewer
#'   than this many sites with calls are dropped before testing. This filters
#'   out windows with poor breadth of coverage. Only applies when the input
#'   table contains a \code{num_sites} column (i.e., windows).
#'   Default is \code{NULL} (no filtering).
#' @param min_samples Minimum number of covered samples required in \strong{each}
#'   group (case and control) at a locus for it to be tested. Loci below this are
#'   dropped \emph{before} BH correction so they do not inflate the multiple-testing
#'   denominator. Loci where either group has no covered samples are always removed
#'   (the test is undefined there) regardless of this setting. Default is
#'   \code{NULL}, which applies only the always-on empty-group removal (min 1 per group).
#' @param min_cov_sample Minimum average coverage per modification site,
#'   estimated as \code{num_calls / num_sites}, required for each INDIVIDUAL
#'   SAMPLE in a window. Sample-window rows falling below this threshold are
#'   dropped before testing (other samples in the same window are unaffected).
#'   Only applies when the input table contains both \code{num_calls} and
#'   \code{num_sites} columns. Default is \code{NULL} (no filtering).
#' @param min_cov_group Minimum average coverage per modification site,
#'   estimated as \code{sum(num_calls) / sum(num_sites)} pooled across all
#'   samples within a GROUP (cases or controls), for a given window. If
#'   either group's pooled coverage falls below this threshold for a window,
#'   the entire window is dropped (all samples, both groups). Only applies
#'   when the input table contains both \code{num_calls} and \code{num_sites}
#'   columns. Default is \code{NULL} (no filtering).
#' @param n_cores Number of PSOCK workers for R-backed tests, default 1.
#'   Workers process separate chromosomes in bounded locus batches and return
#'   Parquet paths. The configured engine memory allowance is shared between
#'   parent and workers. Ignored by SQL methods.
#' @param overwrite Replace an existing output only after all tests and global
#'   correction succeed. FALSE rejects an existing output.
#' @param call_type Deprecated. Use input_table instead.
#' @param loci_per_batch Maximum complete loci per numerical batch. NULL (default)
#'   plans batches from the R memory allowance, method and observed rows per locus.
#'   The effective size is also capped at approximately 250000 sample-locus rows
#'   for input with one row per sample/locus. One locus is never split by sample.
#'
#' @param resume Resume a matching interrupted run. Changed inputs or parameters
#'   require a new output name or resume=FALSE. Recovery data live beside the database.
#' @details
#' Samples are validated using SQL DISTINCT. A chromosome input is staged and
#' clustered once on disk before processing bounded complete-locus batches.
#' SQL methods write directly to the database; R-backed methods collect only a
#' batch. Chromosome staging, sorting and global BH correction may spill under
#' the connection memory limit. R buffers and worker overhead are additional
#' memory consumers. Committed locus batches survive interruption. Parallel workers
#' retain input Parquet and worker databases beside the main database until success.
#' Restart reconstructs staging for unfinished genomic blocks but skips completed fits.
#' Global correction commits as a separate phase before atomic publication.
#'
#' The log_reg method computes the binomial likelihood-ratio test directly from
#' grouped counts for an intercept-plus-group model, without iterative GLM fits.
#' With no design metadata it models neither covariates nor biological overdispersion.
#' Metadata, a non-default design, subjects or calc_type='ebayes' dispatch to
#' calc_mod_model(), whose covariate models use Wald contrasts and whose empirical-Bayes
#' mode moderates Gaussian log-odds variances. Both paths use the bounded worker scheduler.
#' The beta_bin method fits complete locus batches in C++ using analytical
#' derivatives and R's L-BFGS-B optimizer. Its fit_status is ok, boundary, constant,
#' invalid_counts, missing_group, nonconverged or non_nested. Failed fits have
#' missing p-values; constant loci have p=1 and undefined dispersion.
#' Bounds remain mu in [1e-12, 1-1e-12] and phi in [1e-6, 1-1e-6].
#'
#' BH correction is performed globally, after the batches have been combined.
#'
#' @param metadata Optional sample metadata for covariate/subject models; see calc_mod_model().
#' @param design One-sided fixed-effect formula; default ~exp_group.
#' @param contrast Coefficient name or named numeric contrast for design-aware models.
#' @param subject Optional metadata column identifying subjects.
#' @param subject_effect Fixed subject effects or random intercepts.
#' @param covariates Character vector of covariate column names to adjust for in the
#'   \code{"eb_beta_bin"} GLM (e.g. \code{"age"}). The full model is
#'   intercept + group + covariates and the null drops the group term. Values are
#'   taken from \code{sample_meta} and coerced to numeric. Default \code{NULL}
#'   (group-only test). Only valid with \code{calc_type = "eb_beta_bin"}.
#' @param sample_meta Data frame with a \code{sample_name} column plus one column per
#'   entry in \code{covariates}, giving per-sample covariate values. Required when
#'   \code{covariates} is supplied. Default \code{NULL}.
#' @param eb_df_prior Prior weight (pseudo-sample count) for the empirical-Bayes
#'   dispersion shrinkage in \code{"eb_beta_bin"}:
#'   \eqn{\tilde\rho = (\hat\rho\, s + \rho_{prior}\, d_0)/(s + d_0)} with
#'   \eqn{d_0 = } \code{eb_df_prior}. Larger values shrink harder toward the
#'   genome-wide median. Default \code{10}.
#' @return Invisibly returns the updated \code{"mod_db"} object with \code{current_table} set to
#'   the output table name and \code{last_result} set to a data frame preview (head) of the result
#'   table. Retrieve the preview with \code{get_mod_result(mod_db)}; retrieve the full table with
#'   \code{get_mod_table(mod_db, mod_db\$current_table)}.
#'
#' @examples
#' \dontrun{
#' # Specify the path to the database
#' mod_db <- system.file("my_data.mod.db", package = "ModSeqR")
#'
#' # Get methylation statistics for the 'positions' input table without plotting
#' calc_mod_diff(
#'   mod_db = mod_db,
#'   input_table = "positions",
#'   cases = c("Blood1_chr21", "Blood2_chr21", "Blood3_chr21"),
#'   controls = c("Sperm1_chr21", "Sperm2_chr21", "Sperm3_chr21")
#' )
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExistsTable dbRemoveTable dbExecute dbWriteTable dbGetQuery dbListFields
#' @importFrom duckdb duckdb
#' @importFrom parallel makeCluster stopCluster clusterCall parLapply
#' @importFrom dplyr tbl select any_of mutate case_when filter pull summarize inner_join anti_join join_by rename_with collect arrange distinct
#' @importFrom dbplyr sql_render remote_con
#' @importFrom glue glue
#' @importFrom stats fisher.test p.adjust dhyper phyper glm.fit pchisq optim plogis qlogis var
#'
#' @export

calc_mod_diff <- function(mod_db,
                          input_table = "positions",
                          output_table = NULL,
                          cases,
                          controls,
                          mod_type = "mh",
                          calc_type = NULL,
                          min_sites = NULL,
                          min_samples = NULL,
                          min_cov_sample = NULL,
                          min_cov_group = NULL,
                          n_cores = 1L,
                          overwrite = TRUE,
                          call_type = NULL,
                          loci_per_batch = NULL,
                          resume = TRUE, metadata = NULL, design = ~exp_group,
                          contrast = "exp_groupcase", subject = NULL, subject_effect = c("fixed", "random"),
                          covariates = NULL, sample_meta = NULL, eb_df_prior = 10) {
  is_eb <- identical(calc_type, "eb_beta_bin")
  if (!is_eb && (!is.null(covariates) || !is.null(sample_meta))) {
    stop("covariates and sample_meta apply only to calc_type = 'eb_beta_bin'; ",
         "use metadata/design for the other design-aware models.")
  }
  if (!is.null(metadata) || !is.null(subject) || identical(calc_type, "ebayes") || !identical(paste(deparse(design), collapse = ""), "~exp_group")) {
    method <- calc_type %||% "beta_bin"
    if (!method %in% c("log_reg", "beta_bin", "ebayes")) stop("Design-aware models support log_reg, beta_bin or ebayes.")
    if (any(vapply(list(min_sites, min_cov_sample, min_cov_group), Negate(is.null), logical(1)))) stop("Filter coverage before design-aware models with filter_mod_table().")
    return(calc_mod_model(mod_db, cases, controls, metadata, design, contrast, subject, subject_effect,
      family = switch(method,
        log_reg = "binomial",
        beta_bin = "betabinomial",
        ebayes = "ebayes"
      ),
      input_table = call_type %||% input_table, output_table = output_table %||% paste0("mod_diff_", input_table),
      mod_type = mod_type, min_samples = min_samples %||% 2, loci_per_batch = loci_per_batch, resume = resume, overwrite = overwrite, n_cores = n_cores %||% 1
    ))
  }
  start_time <- Sys.time()
  if (!is.null(loci_per_batch)) loci_per_batch <- .window_integer(loci_per_batch, "loci_per_batch", 1000000)

  # Open the database connection
  mod_db <- .modhelper_connectDB(mod_db)

  # Handle deprecated call_type parameter
  if (!is.null(call_type)) {
    warning("'call_type' is deprecated; use 'input_table' instead.", call. = FALSE)
    input_table <- call_type
  }


  # check for input table
  if (!dbExistsTable(.get_con(mod_db), input_table)) {
    stop(
      input_table, " table does not exist. Build it with summarize_mod_positions(), ",
      "summarize_mod_regions(), or summarize_mod_windows()."
    )
  }

  # Minimum column check
  .modhelper_check_cols(.get_con(mod_db), input_table, c("sample_name", "chrom", "start", "end"))

  # Discover available *_counts columns and validate mod_type
  cols <- colnames(dplyr::tbl(.get_con(mod_db), input_table))
  counts_cols <- grep("_counts$", cols, value = TRUE)
  available_labels <- sub("_counts$", "", counts_cols)

  mod_type <- mod_type[1]

  # Allow bare numeric codes: e.g. 17596 -> "m_17596"
  if (grepl("^\\d+$", mod_type)) {
    mod_type <- paste0("m_", mod_type)
  }

  mod_counts_col <- paste0(mod_type, "_counts")
  if (!mod_counts_col %in% cols) {
    stop(
      "Requested mod_type '", mod_type, "' not found in ", input_table, ". ",
      "Available mod types are: ",
      paste(sort(available_labels), collapse = ", "), ".\n",
      "Tip: rebuild ", input_table, " with summarize_* and include mod_code = '", mod_type, "'."
    )
  }
  if (!"num_calls" %in% cols) {
    stop(
      input_table, " is missing required column 'num_calls'. ",
      "Recreate it with the latest summarize_* function."
    )
  }

  if (is.null(output_table) || !nzchar(output_table)) {
    mod_diff_table <- paste0("mod_diff_", input_table)
  } else {
    mod_diff_table <- output_table
  }

  if (identical(input_table, mod_diff_table)) stop("input_table and output_table must differ.")
  mod_diff_id <- as.character(DBI::dbQuoteIdentifier(.get_con(mod_db), mod_diff_table))

  if (DBI::dbExistsTable(.get_con(mod_db), mod_diff_table) && !overwrite) {
    stop("Output table '", mod_diff_table, "' already exists. Set overwrite = TRUE or choose a different output_table.")
  }
  requested_output <- mod_diff_table

  in_dat <-
    dplyr::tbl(.get_con(mod_db), input_table) |>
    dplyr::select(
      sample_name,
      dplyr::any_of(c("region_name", "chrom", "start", "end", "num_sites")),
      num_calls,
      mod_counts = dplyr::all_of(mod_counts_col)
    ) |>
    .mod_assign_groups(cases, controls)

  # Filter windows with insufficient site coverage
  if (!is.null(min_sites) && min_sites > 0) {
    if (!"num_sites" %in% cols) {
      warning(
        "min_sites was set but '", input_table,
        "' has no 'num_sites' column. Filter skipped. ",
        "num_sites is only available for window/region tables."
      )
    } else {
      n_before <- in_dat |>
        dplyr::count() |>
        dplyr::pull(n)

      in_dat <- in_dat |>
        dplyr::filter(num_sites >= min_sites)

      n_after <- in_dat |>
        dplyr::count() |>
        dplyr::pull(n)

      message(
        "Site filter (min_sites = ", min_sites, "): ",
        format(n_after, big.mark = ","), " of ",
        format(n_before, big.mark = ","), " sample-windows passed ",
        "(dropped ", format(n_before - n_after, big.mark = ","), ")."
      )

      if (n_after == 0) {
        stop(
          "All windows were removed by the min_sites filter. ",
          "Try a lower value (current: ", min_sites, ")."
        )
      }

      remaining_samples <- in_dat |>
        dplyr::distinct(sample_name, exp_group) |>
        dplyr::collect()

      missing_cases <- cases[!cases %in% remaining_samples$sample_name]
      missing_ctrls <- controls[!controls %in% remaining_samples$sample_name]

      if (length(missing_cases) > 0) {
        warning(
          "min_sites filter removed ALL windows for case sample(s): ",
          paste(missing_cases, collapse = ", "),
          ". Consider lowering min_sites."
        )
      }
      if (length(missing_ctrls) > 0) {
        warning(
          "min_sites filter removed ALL windows for control sample(s): ",
          paste(missing_ctrls, collapse = ", "),
          ". Consider lowering min_sites."
        )
      }
    }
  }
  # Filter individual sample-windows with insufficient per-site coverage
  if (!is.null(min_cov_sample) && min_cov_sample > 0) {
    if (!"num_sites" %in% cols) {
      warning(
        "min_cov_sample was set but '", input_table,
        "' has no 'num_sites' column. Filter skipped."
      )
    } else {
      n_before <- in_dat |>
        dplyr::count() |>
        dplyr::pull(n)

      in_dat <- in_dat |>
        dplyr::filter(num_sites > 0) |>
        dplyr::mutate(cov_per_site = num_calls / num_sites) |>
        dplyr::filter(cov_per_site >= min_cov_sample)

      n_after <- in_dat |>
        dplyr::count() |>
        dplyr::pull(n)

      message(
        "Sample coverage filter (min_cov_sample = ", min_cov_sample, "): ",
        format(n_after, big.mark = ","), " of ",
        format(n_before, big.mark = ","), " sample-windows passed ",
        "(dropped ", format(n_before - n_after, big.mark = ","), ")."
      )

      if (n_after == 0) {
        stop(
          "All windows were removed by the min_cov_sample filter. ",
          "Try a lower value (current: ", min_cov_sample, ")."
        )
      }

      remaining_samples <- in_dat |>
        dplyr::distinct(sample_name, exp_group) |>
        dplyr::collect()

      missing_cases <- cases[!cases %in% remaining_samples$sample_name]
      missing_ctrls <- controls[!controls %in% remaining_samples$sample_name]

      if (length(missing_cases) > 0) {
        warning(
          "min_cov_sample filter removed ALL windows for case sample(s): ",
          paste(missing_cases, collapse = ", "),
          ". Consider lowering min_cov_sample."
        )
      }
      if (length(missing_ctrls) > 0) {
        warning(
          "min_cov_sample filter removed ALL windows for control sample(s): ",
          paste(missing_ctrls, collapse = ", "),
          ". Consider lowering min_cov_sample."
        )
      }
    }
  }

  # Filter entire windows with insufficient POOLED per-group coverage
  if (!is.null(min_cov_group) && min_cov_group > 0) {
    if (!"num_sites" %in% cols) {
      warning(
        "min_cov_group was set but '", input_table,
        "' has no 'num_sites' column. Filter skipped."
      )
    } else {
      # Genomic-unit key columns present in this table (region_name and/or chrom/start/end)
      window_key <- intersect(colnames(in_dat), c("region_name", "chrom", "start", "end"))

      if (length(window_key) == 0) {
        warning(
          "min_cov_group was set but no window/region key columns ",
          "(region_name / chrom+start+end) were found in '", call_type,
          "'. Filter skipped."
        )
      } else {
        n_before <- in_dat |>
          dplyr::count() |>
          dplyr::pull(n)

        # Pool coverage across all samples within each group, per window
        group_cov <- in_dat |>
          dplyr::filter(num_sites > 0) |>
          dplyr::summarize(
            .by = c(exp_group, dplyr::all_of(window_key)),
            num_calls_grp = sum(num_calls, na.rm = TRUE),
            num_sites_grp = sum(num_sites, na.rm = TRUE)
          ) |>
          dplyr::mutate(cov_per_site_grp = num_calls_grp / num_sites_grp)

        # Windows where EITHER group's pooled coverage misses the bar
        failing_windows <- group_cov |>
          dplyr::filter(cov_per_site_grp < min_cov_group) |>
          dplyr::distinct(dplyr::across(dplyr::all_of(window_key)))

        # Drop those windows entirely (all samples, both groups)
        in_dat <- in_dat |>
          dplyr::anti_join(failing_windows, by = window_key)

        n_after <- in_dat |>
          dplyr::count() |>
          dplyr::pull(n)

        message(
          "Group coverage filter (min_cov_group = ", min_cov_group, "): ",
          format(n_after, big.mark = ","), " of ",
          format(n_before, big.mark = ","), " sample-windows passed ",
          "(dropped ", format(n_before - n_after, big.mark = ","), ")."
        )

        if (n_after == 0) {
          stop(
            "All windows were removed by the min_cov_group filter. ",
            "Try a lower value (current: ", min_cov_group, ")."
          )
        }

        remaining_samples <- in_dat |>
          dplyr::distinct(sample_name, exp_group) |>
          dplyr::collect()

        missing_cases <- cases[!cases %in% remaining_samples$sample_name]
        missing_ctrls <- controls[!controls %in% remaining_samples$sample_name]

        if (length(missing_cases) > 0) {
          warning(
            "min_cov_group filter removed ALL windows for case sample(s): ",
            paste(missing_cases, collapse = ", "),
            ". Consider lowering min_cov_group."
          )
        }
        if (length(missing_ctrls) > 0) {
          warning(
            "min_cov_group filter removed ALL windows for control sample(s): ",
            paste(missing_ctrls, collapse = ", "),
            ". Consider lowering min_cov_group."
          )
        }
      }
    }
  }

  # Check sample names present
  all_samples <- dplyr::pull(dplyr::distinct(in_dat, sample_name), sample_name)
  if (any(!cases %in% all_samples)) {
    missing <- paste(cases[!cases %in% all_samples], collapse = ", ")
    stop("Check case names - some case samples are missing from the data: ", missing)
  }
  if (any(!controls %in% all_samples)) {
    missing <- paste(controls[!controls %in% all_samples], collapse = ", ")
    stop("Check control names - some control samples are not in the data: ", missing)
  }

  if (is_eb) in_dat <- .eb_add_covariates(in_dat, covariates, sample_meta, c(cases, controls))

  # Auto-select calc_type if not provided --------------------------------------
  if (is.null(calc_type)) {
    n_case <- length(cases)
    n_control <- length(controls)

    if (min(n_case, n_control) >= 5) {
      calc_type <- "wilcox"
      # } else if (min(n_case, n_control) >= 2) {
      #   calc_type <- "beta_bin"
    } else {
      calc_type <- "fast_fisher"
    }

    message(
      "Using '", calc_type, "' statistical method",
      " (cases = ", n_case, ", controls = ", n_control, ")..."
    )
  }

  message("Running differential analysis...\n")

  con <- .get_con(mod_db)

  run_parameters <- list(
    block_bp = .mod_block_bp(), buffer_rows = .mod_buffer_rows(), calc_type = calc_type, mod_type = mod_type, min_samples = min_samples, loci_per_batch = loci_per_batch,
    min_sites = min_sites, min_cov_sample = min_cov_sample, min_cov_group = min_cov_group,
    cases = sort(cases), controls = sort(controls), execution = if (!is.null(n_cores) && n_cores > 1 && !calc_type %in% c("wilcox", "welch_t", "prop_z", "quasi_bin")) "parallel" else "serial"
  )
  # Covariate values are part of the input fingerprint (inlined in in_dat).
  if (is_eb) run_parameters$eb_df_prior <- as.numeric(eb_df_prior)
  run <- .mod_start_run(mod_db, "differential", input_table, requested_output,
    run_parameters,
    resume = resume, overwrite = overwrite,
    signature = .mod_fingerprint(con, as.character(dbplyr::sql_render(in_dat)))
  )
  on.exit(.mod_fail_run(con, run), add = TRUE)
  mod_diff_table <- run$result_table
  mod_diff_id <- .mod_qi(con, mod_diff_table)
  # eb_beta_bin's shrunk dispersions are owned by the run, so a resumed run
  # tests against exactly the dispersions its completed batches used.
  eb_disp_table <- if (is_eb) paste0("_modseqr_eb_disp_", .mod_key(con, run$run_id)) else NULL
  if (run$phase == "compute") {
    if (is_eb) {
      eb_vars <- setdiff(.mod_diff_locus_vars(in_dat), "cov_per_site")
      in_dat <- .eb_shrunk_dispersion(in_dat, eb_vars, eb_df_prior, eb_disp_table)
    }
    # Fully-in-DuckDB closed-form tests render straight into the table: they are
    # aggregation-based (GROUP BY locus, no global sort) and need no R round-trip.
    indb_lazy <- list(
      welch_t   = .calc_diff_welch_t,
      prop_z    = .calc_diff_prop_z,
      quasi_bin = .calc_diff_quasi_bin
    )

    sql_methods <- c(indb_lazy, list(wilcox = .calc_diff_wilcox))
    if (calc_type %in% names(sql_methods)) {
      per_batch <- function(slice, gv) if (calc_type == "prop_z") .calc_diff_prop_z(slice, gv) else sql_methods[[calc_type]](slice)
      attr(per_batch, "modseqr_batch_kind") <- if (calc_type == "prop_z") "prop_z" else "sql"
      .calc_diff_stream_by_chrom(in_dat, con, mod_diff_table, mod_type, per_batch,
        loci_per_batch = loci_per_batch, checkpoint = run$run_id
      )
    } else {
      per_batch <- .diff_r_method(calc_type)
      if (!is.null(n_cores) && n_cores > 1L) {
        .calc_diff_stream_parallel(mod_db, input_table, mod_counts_col,
          cases, controls, min_sites, min_cov_sample, min_cov_group,
          con, mod_diff_table, mod_type, calc_type, n_cores, loci_per_batch,
          checkpoint = run, in_dat = if (is_eb) in_dat else NULL
        )
      } else {
        .calc_diff_stream_by_chrom(in_dat, con, mod_diff_table, mod_type, per_batch,
          loci_per_batch = loci_per_batch, checkpoint = run$run_id
        )
      }
    }

    DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET phase='adjust' WHERE run_id=", .mod_qs(con, run$run_id)))
  }
  if (run$phase != "ready") {
    DBI::dbWithTransaction(con, {
      # Coverage filter: drop loci that cannot support a meaningful comparison --
      # either group has no covered samples (num_samples_* is NULL) or fewer than
      # min_samples covered samples. This is applied BEFORE the BH step so that
      # under-powered/degenerate loci do not inflate the multiple-testing denominator.
      # Loci with an empty group are always removed (a test there is undefined);
      # min_samples adds a stricter per-group minimum when supplied.
      if (DBI::dbExistsTable(con, mod_diff_table) &&
        all(c("num_samples_case", "num_samples_control") %in%
          DBI::dbListFields(con, mod_diff_table))) {
        floor_n <- if (!is.null(min_samples) && min_samples > 0) as.integer(min_samples) else 1L
        n_pre <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s", mod_diff_id))$n
        DBI::dbExecute(con, sprintf(
          "DELETE FROM %s
       WHERE num_samples_case IS NULL OR num_samples_control IS NULL
          OR num_samples_case < %d OR num_samples_control < %d",
          mod_diff_id, floor_n, floor_n
        ))
        n_post <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s", mod_diff_id))$n
        if (n_post < n_pre) {
          message(
            "Coverage filter (min_samples = ", floor_n, " per group): kept ",
            format(n_post, big.mark = ","), " of ", format(n_pre, big.mark = ","),
            " loci (dropped ", format(n_pre - n_post, big.mark = ","), ")."
          )
        }
        if (n_post == 0) {
          stop(
            "calc_mod_diff(): every locus was removed by the coverage filter ",
            "(min_samples = ", floor_n, "). Lower min_samples or check sample coverage."
          )
        }
      }

      .mod_adjust_bh(con, mod_diff_table)

      DBI::dbExecute(con, paste0("UPDATE _modseqr_runs SET phase='ready' WHERE run_id=", .mod_qs(con, run$run_id)))
    })
  }
  .mod_batch_completed(run$run_id, "ready")
  .mod_publish(con, run)
  if (is_eb) DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", .mod_qi(con, eb_disp_table)))
  mod_diff_table <- requested_output

  end_time <- Sys.time()
  total_time_difftime <- end_time - start_time

  # Convert the total_time_difftime object to numeric seconds for a reliable comparison
  total_seconds <- as.numeric(total_time_difftime, units = "secs")

  if (total_seconds > 60) {
    # If greater than 60 seconds, convert to numeric minutes for display
    total_minutes <- as.numeric(total_time_difftime, units = "mins")
    message(
      "Mod diff analysis complete! ", mod_diff_table, " table successfully created!",
      "\nTime elapsed: ", round(total_minutes, 2), " minutes\n"
    )
  } else {
    # Otherwise, display in numeric seconds
    message(
      "Mod diff analysis complete! ", mod_diff_table, " table successfully created!",
      "\nTime elapsed: ", round(total_seconds, 2), " seconds\n"
    )
  }

  # Detect table type to give informative message
  table_type <- .modhelper_detect_table_type(.get_con(mod_db), input_table)
  if (table_type == "windows") {
    message("Call collapse_mod_windows() to collapse significant windows.\n")
  }

  # Print a preview of what table looks like
  result_head <- dplyr::tbl(.get_con(mod_db), mod_diff_table) |>
    head() |>
    dplyr::collect()
  print(result_head)

  mod_db$current_table <- mod_diff_table
  mod_db$last_result <- result_head
  mod_db <- .modhelper_cleanup(mod_db)
  invisible(mod_db)
}


## Rebuild the differential input lazy tbl from scratch on a given connection.
## Mirrors the in_dat construction in calc_mod_diff() (column select, exp_group
## labelling, optional min_sites/min_cov_sample/min_cov_group filters) so a
## parallel worker -- which has its own connection and cannot inherit the
## parent's lazy tbl -- reconstructs an identical view. Kept side-effect free
## (no messaging; calc_mod_diff() already reported these filters' effect on
## the serial in_dat, which uses the same source table and predicates).
.build_diff_in_dat <- function(con, input_table, mod_counts_col, cases, controls,
                               min_sites, min_cov_sample = NULL, min_cov_group = NULL) {
  cols <- colnames(dplyr::tbl(con, input_table))
  d <- dplyr::tbl(con, input_table) |>
    dplyr::select(
      sample_name,
      dplyr::any_of(c("region_name", "chrom", "start", "end", "num_sites")),
      num_calls,
      mod_counts = dplyr::all_of(mod_counts_col)
    ) |>
    .mod_assign_groups(cases, controls)

  if (!is.null(min_sites) && min_sites > 0 && "num_sites" %in% cols) {
    d <- dplyr::filter(d, num_sites >= min_sites)
  }

  if (!is.null(min_cov_sample) && min_cov_sample > 0 && "num_sites" %in% cols) {
    d <- d |>
      dplyr::filter(num_sites > 0) |>
      dplyr::mutate(cov_per_site = num_calls / num_sites) |>
      dplyr::filter(cov_per_site >= min_cov_sample)
  }

  if (!is.null(min_cov_group) && min_cov_group > 0 && "num_sites" %in% cols) {
    window_key <- intersect(colnames(d), c("region_name", "chrom", "start", "end"))
    if (length(window_key) > 0) {
      group_cov <- d |>
        dplyr::filter(num_sites > 0) |>
        dplyr::summarize(
          .by = c(exp_group, dplyr::all_of(window_key)),
          num_calls_grp = sum(num_calls, na.rm = TRUE),
          num_sites_grp = sum(num_sites, na.rm = TRUE)
        ) |>
        dplyr::mutate(cov_per_site_grp = num_calls_grp / num_sites_grp)

      failing_windows <- group_cov |>
        dplyr::filter(cov_per_site_grp < min_cov_group) |>
        dplyr::distinct(dplyr::across(dplyr::all_of(window_key)))

      d <- d |> dplyr::anti_join(failing_windows, by = window_key)
    }
  }

  d
}


## Calculate p-values using Wilcoxon rank-sum test, fully in DuckDB SQL.
## Uses midranks (average of tied row numbers) for the U statistic, the standard
## tie-corrected variance formula, and the Abramowitz & Stegun 26.2.16 normal CDF
## approximation (max error ~7.5e-8). Always uses the normal approximation with
## continuity correction (wilcox.test(exact=FALSE, correct=TRUE)).
## Returns a tbl_lazy; connection-time spill-to-disk config handles datasets that
## exceed RAM within a single query.
.calc_diff_wilcox <- function(in_dat) {
  con <- dbplyr::remote_con(in_dat)
  group_vars <- setdiff(
    colnames(in_dat),
    c("sample_name", "exp_group", "num_calls", "mod_counts", "num_sites")
  )

  qi <- function(nms) {
    paste(
      vapply(nms, function(nm) as.character(DBI::dbQuoteIdentifier(con, nm)), character(1)),
      collapse = ", "
    )
  }

  src_sql <- as.character(dbplyr::sql_render(in_dat))
  gvars_sql <- qi(group_vars)

  sql <- glue::glue("
    WITH
    _frac AS (
      SELECT *, mod_counts * 1.0 / num_calls AS _mf
      FROM ({src_sql}) _s
      WHERE num_calls > 0 AND mod_counts IS NOT NULL
    ),
    _rn AS (
      SELECT *,
        ROW_NUMBER() OVER (PARTITION BY {gvars_sql} ORDER BY _mf) AS _row_n
      FROM _frac
    ),
    _ranked AS (
      SELECT *,
        AVG(CAST(_row_n AS DOUBLE)) OVER (PARTITION BY {gvars_sql}, _mf) AS _rank
      FROM _rn
    ),
    _grp AS (
      SELECT
        {gvars_sql}, exp_group,
        COUNT(*)        AS _n_g,
        SUM(_rank)      AS _rank_sum,
        SUM(num_calls)  AS _nc_g,
        SUM(mod_counts) AS _mc_g,
        AVG(_mf)        AS _mf_avg
      FROM _ranked
      GROUP BY {gvars_sql}, exp_group
    ),
    _tg AS (
      SELECT {gvars_sql}, _mf, COUNT(*) AS _t
      FROM _ranked
      GROUP BY {gvars_sql}, _mf
    ),
    _ties AS (
      SELECT {gvars_sql},
        SUM(POWER(CAST(_t AS DOUBLE), 3) - CAST(_t AS DOUBLE)) AS _tie_sum
      FROM _tg
      GROUP BY {gvars_sql}
    ),
    _locus AS (
      SELECT
        {gvars_sql},
        MAX(CASE WHEN exp_group = 'case'    THEN _n_g      END) AS num_samples_case,
        MAX(CASE WHEN exp_group = 'control' THEN _n_g      END) AS num_samples_control,
        MAX(CASE WHEN exp_group = 'case'    THEN _nc_g     END) AS num_calls_case,
        MAX(CASE WHEN exp_group = 'control' THEN _nc_g     END) AS num_calls_control,
        MAX(CASE WHEN exp_group = 'case'    THEN _mc_g     END) AS mod_counts_case,
        MAX(CASE WHEN exp_group = 'control' THEN _mc_g     END) AS mod_counts_control,
        MAX(CASE WHEN exp_group = 'case'    THEN _mf_avg   END) AS mod_frac_case,
        MAX(CASE WHEN exp_group = 'control' THEN _mf_avg   END) AS mod_frac_control,
        MAX(CASE WHEN exp_group = 'case'    THEN _rank_sum END) AS _W,
        MAX(CASE WHEN exp_group = 'case'    THEN _n_g      END) AS _n1,
        MAX(CASE WHEN exp_group = 'control' THEN _n_g      END) AS _n2
      FROM _grp
      GROUP BY {gvars_sql}
    ),
    _u AS (
      SELECT l.*,
        COALESCE(t._tie_sum, 0.0)      AS _tie_sum,
        _n1 * _n2 * 1.0 / 2.0         AS _mu_U,
        _W - _n1 * (_n1 + 1.0) / 2.0  AS _U,
        SQRT(
          _n1 * _n2 * 1.0 / 12.0 * (
            (_n1 + _n2 + 1.0) -
            COALESCE(t._tie_sum, 0.0) /
              NULLIF((_n1 + _n2) * (_n1 + _n2 - 1.0), 0.0)
          )
        ) AS _sig
      FROM _locus l
      LEFT JOIN _ties t USING ({gvars_sql})
    ),
    _z AS (
      SELECT *,
        CASE
          WHEN _sig IS NULL OR _sig = 0.0 THEN NULL
          WHEN _U > _mu_U THEN (_U - _mu_U - 0.5) / _sig
          WHEN _U < _mu_U THEN (_U - _mu_U + 0.5) / _sig
          ELSE 0.0
        END AS _z
      FROM _u
    ),
    _cdf AS (
      SELECT *,
        1.0 / (1.0 + 0.2316419 * ABS(_z))                        AS _t1,
        (1.0 / SQRT(2.0 * PI())) * EXP(-POWER(ABS(_z), 2) / 2.0) AS _phi
      FROM _z
    )
    SELECT
      {gvars_sql},
      num_samples_case,
      num_samples_control,
      num_calls_case,
      num_calls_control,
      mod_counts_case,
      mod_counts_control,
      mod_frac_case,
      mod_frac_control,
      mod_frac_case - mod_frac_control AS meth_diff,
      CASE WHEN _z IS NULL THEN NULL
      ELSE LEAST(2.0 * _phi * (
           0.319381530  * _t1
         - 0.356563782  * POWER(_t1, 2)
         + 1.781477937  * POWER(_t1, 3)
         - 1.821255978  * POWER(_t1, 4)
         + 1.330274429  * POWER(_t1, 5)
      ), 1.0) END AS p_val
    FROM _cdf
  ")

  dplyr::tbl(con, dplyr::sql(sql))
}


## Calculate p-values using Fisher exact test, for one chromosome's slice.
## Called once per complete-locus batch by .calc_diff_stream_by_chrom(). Runs a single SQL
## conditional aggregation over the slice (one row per locus, already pivoted),
## collects that compact result into R, runs vectorized Fisher, and returns a
## data frame. R input is bounded to the current locus batch.
.calc_diff_fisher <- function(in_dat, group_vars, calc_type) {
  pooled <- .mod_pooled_prepare(in_dat, group_vars, "fast_fisher")
  dat <- DBI::dbGetQuery(dbplyr::remote_con(pooled), as.character(dbplyr::sql_render(pooled)))
  dat <- dat[!is.na(dat$num_calls_case) & !is.na(dat$num_calls_control) &
    dat$num_calls_case > 0 & dat$num_calls_control > 0, , drop = FALSE]
  if (nrow(dat) == 0) {
    return(data.frame())
  }

  dat$c_counts_case <- dat$num_calls_case - dat$mod_counts_case
  dat$c_counts_control <- dat$num_calls_control - dat$mod_counts_control
  dat$mod_frac_case <- dat$mod_counts_case / dat$num_calls_case
  dat$mod_frac_control <- dat$mod_counts_control / dat$num_calls_control
  dat$meth_diff <- dat$mod_frac_case - dat$mod_frac_control

  dat$p_val <- switch(calc_type,
    fast_fisher = .fast_fisher(
      q = dat$mod_counts_case,
      m = dat$mod_counts_case + dat$mod_counts_control,
      n = dat$c_counts_case + dat$c_counts_control,
      k = dat$num_calls_case
    ),
    r_fisher = .r_fisher(
      a = dat$mod_counts_control,
      b = dat$mod_counts_case,
      c = dat$c_counts_control,
      d = dat$c_counts_case
    )
  )
  dat
}

.fast_fisher <- function(q, m, n, k) {
  # Calculate values once
  dhyper_val <- 0.5 * dhyper(q, m, n, k)

  pval_right <- phyper(q, m, n, k, lower.tail = FALSE) + dhyper_val
  pval_left <- phyper(q - 1, m, n, k, lower.tail = TRUE) + dhyper_val

  # Return min tail * 2
  pmin(pval_right, pval_left) * 2
}

# old fast fisher
# .fast_fisher <- function(q, m, n, k)
# {
#   # derived from https://github.com/al2na/methylKit/issues/96
#
#   mat <- cbind(q, m, n, k)
#
#   apply(mat, 1,
#         \(qmnk)
#         {
#           dhyper_val <- 0.5 * dhyper(x = qmnk[1], m = qmnk[2],
#                                      n = qmnk[3], k = qmnk[4])
#
#           pval_right <- phyper(q = qmnk[1], m = qmnk[2],
#                                n = qmnk[3], k = qmnk[4],
#                                lower.tail = FALSE) + dhyper_val
#
#           pval_left  <- phyper(q = qmnk[1] - 1, m = qmnk[2],
#                                n = qmnk[3], k = qmnk[4],
#                                lower.tail = TRUE) + dhyper_val
#
#           return(ifelse(test = pval_right > pval_left,
#                         yes  = pval_left * 2,
#                         no   = pval_right * 2))
#         })
# }


.r_fisher <- function(a, b, c, d) {
  mat <- cbind(a, b, c, d)

  apply(
    mat, 1,
    \(x)        {
      fisher.test(matrix(x, 2))$p.val
    }
  )
}


# SQL reduces complete sample/locus batches to one row per locus. The fitted
# probabilities for this intercept + group model are the pooled fractions.
.calc_diff_logreg <- function(in_dat, group_vars) {
  pooled <- .mod_pooled_prepare(in_dat, group_vars, "log_reg")
  dat <- DBI::dbGetQuery(dbplyr::remote_con(pooled), as.character(dbplyr::sql_render(pooled)))
  if (!nrow(dat)) {
    return(data.frame())
  }
  dat$meth_diff <- dat$mod_frac_case - dat$mod_frac_control
  dat$p_val <- .binomial_group_lrt(
    dat$mod_counts_case, dat$num_calls_case,
    dat$mod_counts_control, dat$num_calls_control
  )
  dat$p_val[dat$invalid_counts > 0] <- NA_real_
  dat$invalid_counts <- NULL
  dat
}

# Twice the binomial log-likelihood gain for separate group probabilities.
# log1p preserves small effects; zero-count terms have their limiting value 0.
.binomial_group_lrt <- function(x1, n1, x0, n0) {
  p <- rep(NA_real_, length(x1))
  ok <- is.finite(x1) & is.finite(n1) & is.finite(x0) & is.finite(n0) &
    n1 > 0 & n0 > 0 & x1 >= 0 & x0 >= 0 & x1 <= n1 & x0 <= n0
  if (!any(ok)) {
    return(p)
  }
  x1 <- x1[ok]
  n1 <- n1[ok]
  x0 <- x0[ok]
  n0 <- n0[ok]
  pooled <- (x1 + x0) / (n1 + n0)
  term <- function(x, n, expected) {
    z <- numeric(length(x))
    use <- x > 0
    z[use] <- x[use] * log1p((x[use] / n[use] - expected[use]) / expected[use])
    z
  }
  dev <- 2 * (term(x1, n1, pooled) + term(n1 - x1, n1, 1 - pooled) +
    term(x0, n0, pooled) + term(n0 - x0, n0, 1 - pooled))
  p[ok] <- stats::pchisq(pmax(dev, 0), df = 1, lower.tail = FALSE)
  p
}

# Retained internal scalar entry point for reference checks and callers.
.logreg <- function(mod_frac, cov, exp_group) {
  ok <- is.finite(mod_frac) & is.finite(cov) & cov > 0 & !is.na(exp_group)
  if (any(mod_frac[ok] < 0 | mod_frac[ok] > 1)) {
    return(NA_real_)
  }
  take <- ok & exp_group == "case"
  other <- ok & exp_group == "control"
  .binomial_group_lrt(
    sum(mod_frac[take] * cov[take]), sum(cov[take]),
    sum(mod_frac[other] * cov[other]), sum(cov[other])
  )
}
