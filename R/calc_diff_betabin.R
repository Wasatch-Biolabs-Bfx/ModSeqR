.bb_lrt <- function(x_case, n_case, x_ctrl, n_ctrl) {
  out <- bb_batch_cpp(as.numeric(c(x_case, x_ctrl)), as.numeric(c(n_case, n_ctrl)),
    c(rep.int(0L, length(x_case)), rep.int(1L, length(x_ctrl))),
    as.integer(c(0, length(x_case) + length(x_ctrl))))
  as.list(out[1, ])
}

#' Beta-Binomial Differential Modification Test
#'
#' Internal function called by \code{calc_mod_diff()} when \code{calc_type = "beta_bin"}.
#' Implements a beta-binomial model that accounts for biological variability
#' (overdispersion) across replicates. Both groups share a dispersion parameter.
#' The asymptotic likelihood-ratio test does not guarantee calibration with few
#' replicates, unequal group dispersions, or coverage related to modification.
#' Inspect fit status and validate the model for the experimental design.
#'
#' @section Model:
#' At each genomic locus, each sample's modified-read count is modelled as:
#' \deqn{X_i \sim \mathrm{BetaBinomial}(n_i,\; \alpha,\; \beta)}
#' where \eqn{n_i} is the total read count for sample \eqn{i}, and
#' \eqn{\alpha, \beta} are the beta distribution shape parameters shared
#' across samples within a group.
#'
#' We reparameterise to \eqn{\mu = \alpha / (\alpha + \beta)} (mean modification
#' fraction) and \eqn{\phi = 1 / (\alpha + \beta + 1)} (overdispersion, 0-1).
#'
#' A likelihood-ratio test compares:
#' \itemize{
#'   \item \strong{H0 (null):} one shared \eqn{\mu} for both groups
#'   \item \strong{H1 (alt):}  separate \eqn{\mu_{case}} and \eqn{\mu_{control}}
#' }
#' Both models share a single overdispersion parameter \eqn{\phi}.
#' The test statistic \eqn{-2 \log(\Lambda)} is compared to a \eqn{\chi^2_1}
#' distribution to obtain a p-value.
#'
#' @param in_dat A lazy \code{tbl} (DuckDB-backed) with columns:
#'   \code{sample_name}, grouping columns (e.g. \code{chrom}, \code{start},
#'   \code{end}, \code{region_name}), \code{num_calls}, \code{mod_counts},
#'   and \code{exp_group} (\code{"case"} or \code{"control"}).
#'
#' @param group_vars Columns identifying one locus.
#' @return A data.frame with one row per locus containing:
#'   \describe{
#'     \item{grouping columns}{e.g. chrom, start, end, region_name}
#'     \item{num_samples_case / num_samples_control}{sample counts per group}
#'     \item{num_calls_case / num_calls_control}{total reads per group}
#'     \item{mod_counts_case / mod_counts_control}{total modified reads per group}
#'     \item{mod_frac_case / mod_frac_control}{mean per-sample mod fraction}
#'     \item{meth_diff}{difference between fitted case and control means}
#'     \item{overdispersion}{estimated phi}
#'     \item{p_val}{likelihood-ratio test p-value}
#'   }
#'   Additional columns report lrt_stat, fit_status, null_convergence and alt_convergence.
#'   Failed fits have missing p-values. Constant loci have p=1 and undefined dispersion.
#'
#' @details
#' The beta-binomial log-likelihood for a single observation is:
#' \deqn{\log P(x | n, \mu, \phi) =
#'   \log\binom{n}{x}
#'   + \sum_{j=0}^{x-1} \log(\mu(1-\phi)/\phi + j)
#'   + \sum_{j=0}^{n-x-1} \log((1-\mu)(1-\phi)/\phi + j)
#'   - \sum_{j=0}^{n-1} \log((1-\phi)/\phi + j)}
#'
#' When \eqn{\phi \to 0}, the beta-binomial reduces to a standard binomial.
#' Optimisation uses \code{stats::optim(method = "L-BFGS-B")} with logit/log
#' transforms for numerical stability.
#'
#' A compiled C++ batch routine uses R math functions and R's L-BFGS-B optimizer.
#' Analytical gradients and cached likelihood constants avoid repeated R callbacks.
#'
#' @keywords internal


# The scheduler supplies a bounded complete-locus batch. Sort once, then cross
# the R/C++ boundary once with contiguous numeric observations and locus offsets.
.calc_diff_betabin <- function(in_dat, group_vars) {
  con <- dbplyr::remote_con(in_dat)
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  src <- as.character(dbplyr::sql_render(in_dat))
  gv <- paste(qi(group_vars), collapse = ",")
  # Transfer each locus key once, and only four numeric columns per observation.
  # DuckDB does the ordering; no R arrange/group_rows/unlist copies are needed.
  keys <- DBI::dbGetQuery(con, paste0("SELECT DISTINCT ", gv, " FROM (", src, ") s ORDER BY ", gv))
  dat <- DBI::dbGetQuery(con, paste0("SELECT DENSE_RANK() OVER (ORDER BY ", gv,
    ") AS locus_id,CASE exp_group WHEN 'case' THEN 0 WHEN 'control' THEN 1 END AS group_id,",
    "num_calls::DOUBLE AS n,mod_counts::DOUBLE AS x FROM (", src, ") s ORDER BY ",
    gv, ",exp_group,sample_name"))
  if (!nrow(dat)) return(data.frame())
  sizes <- tabulate(as.integer(dat$locus_id), nbins = nrow(keys))
  result <- bb_batch_cpp(dat$x, dat$n, dat$group_id,
    as.integer(c(0, cumsum(sizes))))
  dplyr::bind_cols(keys, result)
}
