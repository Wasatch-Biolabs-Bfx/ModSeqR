test_that("direct binomial LRT matches GLMs and retains boundary behavior", {
  set.seed(213)
  for (i in seq_len(40)) {
    n <- sample(10:1000, 40, TRUE)
    group <- rep(c("case", "control"), each = 20)
    x <- rbinom(40, n, rep(runif(2, .05, .95), each = 20))
    fit <- stats::glm(cbind(x, n-x) ~ group, family = stats::binomial())
    p <- stats::pchisq(fit$null.deviance-fit$deviance, 1, lower.tail = FALSE)
    expect_equal(.logreg(x/n, n, group), p, tolerance = 1e-9)
  }
  expect_equal(.binomial_group_lrt(c(0,10,0,5), rep(10,4), c(0,10,10,5), rep(10,4)),
               c(1,1,stats::pchisq(40*log(2),1,lower.tail=FALSE),1), tolerance=1e-12)
  expect_true(is.na(.binomial_group_lrt(11,10,5,10)))
  expect_true(is.na(.binomial_group_lrt(0,0,5,10)))
  expect_true(is.na(.logreg(c(.5, NA), c(10,10), c("case","control"))))
})

test_that("compiled beta-binomial likelihood and analytical derivatives match independent R calculations", {
  set.seed(812)
  n <- sample(10:200, 40, TRUE); x <- rbinom(40,n,.4); group <- rep(0:1,each=20)
  for (par in list(qlogis(c(.3,.1)), qlogis(c(.3,.7,.2)), qlogis(c(.01,.99,.7)), qlogis(c(.4,.5,.0001)))) {
    alternative <- length(par)==3
    objective <- function(p) {
      mu <- plogis(p[if (alternative) 1:2 else c(1,1)])
      phi <- plogis(tail(p,1))
      -sum(vapply(0:1, function(g) bb_reference$loglik(x[group==g],n[group==g],mu[g+1],phi), numeric(1)))
    }
    native <- bb_objective_cpp(x,n,group,par)
    fd <- vapply(seq_along(par), function(j) {
      a<-b<-par; a[j]<-a[j]+1e-5; b[j]<-b[j]-1e-5
      (objective(a)-objective(b))/2e-5
    }, numeric(1))
    expect_equal(native$value, objective(par), tolerance=1e-9)
    expect_equal(native$gradient,fd,tolerance=2e-5)
  }
})

test_that("compiled beta-binomial fits agree with the R reference on varied replicated loci", {
  set.seed(182)
  for (i in 1:30) {
    samples <- sample(c(5,20,100),1)
    n <- sample(20:100,samples*2,TRUE)
    mu <- rep(runif(2,.1,.9),each=samples)
    phi <- runif(1,.05,.4)
    x <- rbinom(length(n),n,rbeta(length(n),mu*(1-phi)/phi,(1-mu)*(1-phi)/phi))
    group <- rep(0:1,each=samples)
    got <- bb_batch_cpp(x,n,group,as.integer(c(0,length(n))))
    old <- bb_reference$lrt(x[group==0],n[group==0],x[group==1],n[group==1])
    expect_true(got$fit_status %in% c("ok","boundary"))
    expect_equal(got$p_val,old$p_val,tolerance=2e-5)
    expect_equal(got$meth_diff,old$mu_case-old$mu_ctrl,tolerance=2e-4)
    expect_equal(got$overdispersion,old$phi,tolerance=2e-4)
  }
})

test_that("native batches mark invalid, missing, constant and unconverged loci", {
  batch <- function(x,n,group=rep(0:1,each=2),maxit=200L)
    bb_batch_cpp(x,n,group,as.integer(c(0,length(x))),maxit)
  for (x in list(rep(0,4),rep(20,4))) {
    got <- batch(x,rep(20,4))
    expect_equal(got$fit_status,"constant")
    expect_equal(got$p_val,1)
    expect_true(is.na(got$overdispersion))
  }
  expect_equal(batch(c(2,NA,1,3),rep(20,4))$fit_status,"invalid_counts")
  expect_equal(batch(c(2,21,1,3),rep(20,4))$fit_status,"invalid_counts")
  expect_equal(batch(c(2,2.5,1,3),rep(20,4))$fit_status,"invalid_counts")
  expect_equal(batch(c(0,0,1,3),c(0,0,20,20))$fit_status,"missing_group")
  failed <- batch(c(2,8,12,19),rep(20,4),maxit=1L)
  expect_equal(failed$fit_status,"nonconverged")
  expect_true(is.na(failed$p_val))
  expect_error(bb_batch_cpp(c(1,2),c(10,10),c(0L,2L),c(0L,2L)),"Groups")
  expect_error(bb_batch_cpp(c(1,2),c(10,10),c(0L,1L),c(0L,3L)),"dimensions")
})

test_that("logistic SQL aggregation collects only per-locus summaries", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown=TRUE))
  dat <- expand.grid(sample_name=paste0("s",1:40),start=1:4,stringsAsFactors=FALSE)
  dat$chrom<-"chr1";dat$end<-dat$start+1;dat$num_calls<-20L
  dat$mod_counts<-rep(c(rep(8L,20),rep(12L,20)),4)
  dat$exp_group<-rep(rep(c("case","control"),each=20),4)
  DBI::dbWriteTable(con,"p",dat)
  got <- with_mocked_bindings(.package="dplyr", collect=function(...) stop("unexpected collect"),
    .calc_diff_logreg(dplyr::tbl(con,"p"),c("chrom","start","end")))
  expect_equal(nrow(got),4)
  expect_equal(got$p_val,rep(.logreg(dat$mod_counts[1:40]/20,rep(20,40),dat$exp_group[1:40]),4))
})

test_that("a nearly null fit agrees with a tightly converged independent optimizer", {
  fixture <- dget(test_path("fixtures","betabin-near-null.R"))
  x<-fixture$x; n<-fixture$n; group<-fixture$group
  objective <- function(par) {
    mu<-plogis(if(length(par)==2) rep(par[1],2) else par[1:2])
    phi<-plogis(tail(par,1))
    -sum(vapply(0:1,function(g) bb_reference$loglik(x[group==g],n[group==g],mu[g+1],phi),numeric(1)))
  }
  reference <- function(alt) {
    fits <- lapply(c(.01,.1,.5),function(phi) {
      mu <- if(alt) vapply(0:1,function(g)sum(x[group==g])/sum(n[group==g]),numeric(1)) else sum(x)/sum(n)
      start<-qlogis(c(mu,phi))
      stats::nlminb(start,objective,
        lower=qlogis(c(rep(1e-12,length(mu)),1e-6)),
        upper=qlogis(c(rep(1-1e-12,length(mu)),1-1e-6)),
        control=list(rel.tol=1e-12,x.tol=1e-10,iter.max=1000,eval.max=2000))
    })
    min(vapply(fits,`[[`,numeric(1),"objective"))
  }
  expected<-stats::pchisq(2*(reference(FALSE)-reference(TRUE)),1,lower.tail=FALSE)
  got<-bb_batch_cpp(x,n,group,as.integer(c(0,length(x))))
  expect_equal(got$p_val,expected,tolerance=2e-7)
})
