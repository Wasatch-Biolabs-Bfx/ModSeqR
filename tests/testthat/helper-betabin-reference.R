# Independent reference: R implementation from commit 1113ec4.
bb_reference <- local({
.bb_loglik <- function(x, n, mu, phi)
{
  # Guard against boundary values
  mu  <- pmax(pmin(mu, 1 - 1e-12), 1e-12)
  phi <- pmax(pmin(phi, 1 - 1e-6), 1e-6)

  alpha <- mu * (1 - phi) / phi
  beta  <- (1 - mu) * (1 - phi) / phi

  ll <- lchoose(n, x) +
    lbeta(x + alpha, n - x + beta) -
    lbeta(alpha, beta)

  sum(ll)
}


# ===========================================================================
# Fit the NULL model: one shared mu, one shared phi across all samples
# ===========================================================================
.bb_fit_null <- function(x, n)
{
  # Starting values from method of moments
  p_hat <- sum(x) / sum(n)
  p_hat <- pmax(pmin(p_hat, 0.999), 0.001)

  # Starting phi from variance of per-sample fractions
  fracs <- x / pmax(n, 1)
  if (length(fracs) > 1 && stats::var(fracs) > 0) {
    v <- stats::var(fracs)
    p_bar <- mean(fracs)
    n_bar <- mean(n)
    # Method of moments phi estimate
    phi_start <- max((v - p_bar * (1 - p_bar) / n_bar) /
                       (p_bar * (1 - p_bar) * (1 - 1/n_bar)), 0.01)
    phi_start <- min(phi_start, 0.99)
  } else {
    phi_start <- 0.01
  }

  # Optimise on logit(mu) and log(phi/(1-phi)) for unconstrained space
  start <- c(stats::qlogis(p_hat), stats::qlogis(phi_start))

  neg_ll <- function(par) {
    mu  <- stats::plogis(par[1])
    phi <- stats::plogis(par[2])
    -.bb_loglik(x, n, mu, phi)
  }

  fit <- tryCatch(
    stats::optim(start, neg_ll, method = "L-BFGS-B"),
    error = function(e) list(par = start, value = neg_ll(start),
                             convergence = 1)
  )

  list(
    mu    = stats::plogis(fit$par[1]),
    phi   = stats::plogis(fit$par[2]),
    loglik = -fit$value,
    convergence = fit$convergence
  )
}


# ===========================================================================
# Fit the ALTERNATIVE model: separate mu per group, shared phi
# ===========================================================================
.bb_fit_alt <- function(x_case, n_case, x_ctrl, n_ctrl)
{
  # Starting values per group
  mu_case_start <- sum(x_case) / max(sum(n_case), 1)
  mu_ctrl_start <- sum(x_ctrl) / max(sum(n_ctrl), 1)
  mu_case_start <- pmax(pmin(mu_case_start, 0.999), 0.001)
  mu_ctrl_start <- pmax(pmin(mu_ctrl_start, 0.999), 0.001)

  # Shared phi from pooled variance
  fracs <- c(x_case / pmax(n_case, 1), x_ctrl / pmax(n_ctrl, 1))
  if (length(fracs) > 1 && stats::var(fracs) > 0) {
    v <- stats::var(fracs)
    p_bar <- mean(fracs)
    n_bar <- mean(c(n_case, n_ctrl))
    phi_start <- max((v - p_bar * (1 - p_bar) / n_bar) /
                       (p_bar * (1 - p_bar) * (1 - 1/n_bar)), 0.01)
    phi_start <- min(phi_start, 0.99)
  } else {
    phi_start <- 0.01
  }

  start <- c(stats::qlogis(mu_case_start),
             stats::qlogis(mu_ctrl_start),
             stats::qlogis(phi_start))

  neg_ll <- function(par) {
    mu_c <- stats::plogis(par[1])
    mu_t <- stats::plogis(par[2])
    phi  <- stats::plogis(par[3])
    -(.bb_loglik(x_case, n_case, mu_c, phi) +
        .bb_loglik(x_ctrl, n_ctrl, mu_t, phi))
  }

  fit <- tryCatch(
    stats::optim(start, neg_ll, method = "L-BFGS-B"),
    error = function(e) list(par = start, value = neg_ll(start),
                             convergence = 1)
  )

  list(
    mu_case = stats::plogis(fit$par[1]),
    mu_ctrl = stats::plogis(fit$par[2]),
    phi     = stats::plogis(fit$par[3]),
    loglik  = -fit$value,
    convergence = fit$convergence
  )
}


# ===========================================================================
# Likelihood-ratio test for one locus
# ===========================================================================
.bb_lrt <- function(x_case, n_case, x_ctrl, n_ctrl)
{
  # If all counts are zero on either side, can't test
  if (sum(n_case) == 0 || sum(n_ctrl) == 0) {
    return(list(p_val = NA_real_, mu_case = NA_real_, mu_ctrl = NA_real_,
                phi = NA_real_))
  }

  # Null: shared mu across both groups
  null_fit <- .bb_fit_null(c(x_case, x_ctrl), c(n_case, n_ctrl))

  # Alt: separate mu per group
  alt_fit  <- .bb_fit_alt(x_case, n_case, x_ctrl, n_ctrl)

  # LRT statistic: -2 * (loglik_null - loglik_alt)
  lrt_stat <- -2 * (null_fit$loglik - alt_fit$loglik)
  lrt_stat <- max(lrt_stat, 0)  # numerical floor

  # 1 df (one extra parameter: mu_case vs mu_ctrl)
  p_val <- stats::pchisq(lrt_stat, df = 1, lower.tail = FALSE)

  list(
    p_val   = p_val,
    mu_case = alt_fit$mu_case,
    mu_ctrl = alt_fit$mu_ctrl,
    phi     = alt_fit$phi
  )
}



list(loglik = .bb_loglik, null = .bb_fit_null, alt = .bb_fit_alt, lrt = .bb_lrt)
})
