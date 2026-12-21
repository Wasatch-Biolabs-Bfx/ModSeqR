# Rscript benchmark-numerics.R baseline_checkout installed_library output_csv
# Baseline: 1113ec4. Synthetic single-process timings; not a capacity claim.
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==3)
.libPaths(c(args[2],.libPaths()))
suppressPackageStartupMessages({library(ModSeqR);library(DBI)})
old <- new.env(parent=asNamespace("ModSeqR"))
for (f in c("calc_mod_diff.R","calc_diff_betabin.R")) sys.source(file.path(args[1],"R",f),old)
set.seed(824)
reps <- 100L; loci <- 1000L
n <- sample(10:80,2*reps*loci,TRUE)
mu <- rep(rep(runif(2*loci,.1,.9),each=reps),1)
phi <- rep(runif(loci,.05,.3),each=2*reps)
x <- rbinom(length(n),n,rbeta(length(n),mu*(1-phi)/phi,(1-mu)*(1-phi)/phi))
group <- rep(rep(0:1,each=reps),loci)
offsets <- as.integer(seq(0,length(n),by=2*reps))
indices <- split(seq_along(n),rep(seq_len(loci),each=2*reps))
results <- list()
measure <- function(stage,method,implementation,fn) {
  gc()
  t <- system.time(value <- fn())[["elapsed"]]
  results[[length(results)+1L]] <<- data.frame(stage,method,implementation,
    samples_per_group=reps,loci,seconds=t)
  value
}
a <- measure("kernel","log_reg","reference",function() vapply(indices,function(i)
  old$.logreg(x[i]/n[i],n[i],ifelse(group[i]==0,"case","control")),numeric(1)))
b <- measure("kernel","log_reg","direct",function() {
  sx <- rowsum(x,rep(seq_len(2*loci),each=reps))[,1]
  sn <- rowsum(n,rep(seq_len(2*loci),each=reps))[,1]
  ModSeqR:::.binomial_group_lrt(sx[seq(1,2*loci,2)],sn[seq(1,2*loci,2)],
    sx[seq(2,2*loci,2)],sn[seq(2,2*loci,2)])
})
cat("Logistic maximum absolute p difference:",max(abs(a-b)),"\n")
a <- measure("kernel","beta_bin","reference",function() vapply(indices,function(i)
  old$.bb_lrt(x[i[group[i]==0]],n[i[group[i]==0]],x[i[group[i]==1]],n[i[group[i]==1]])$p_val,numeric(1)))
b <- measure("kernel","beta_bin","compiled",function() ModSeqR:::bb_batch_cpp(x,n,group,offsets))
print(table(b$fit_status))
cat("Beta-binomial maximum absolute p difference:",max(abs(a-b$p_val),na.rm=TRUE),"\n")
cat("Beta-binomial p differences > 1e-4:",sum(abs(a-b$p_val)>1e-4,na.rm=TRUE),"\n")
finite <- is.finite(log(a)) & is.finite(log(b$p_val))
cat("Beta-binomial maximum absolute log-p difference:",max(abs(log(a[finite])-log(b$p_val[finite]))),"\n")
# End-to-end includes chromosome staging, result writes, and global BH.
path <- tempfile(fileext=".mod.db")
con <- dbConnect(duckdb::duckdb(path))
samples <- c(paste0("case",seq_len(reps)),paste0("control",seq_len(reps)))
dat <- data.frame(sample_name=rep(samples,loci),
  chrom=rep(rep(c("chr1","chr2"),length.out=loci),each=2*reps),
  start=rep(seq_len(loci),each=2*reps),num_calls=n,mh_counts=x)
dat$end <- dat$start+1L
dbWriteTable(con,"positions",dat);dbDisconnect(con,shutdown=TRUE)
m <- connect_mod_db(path,memory_limit="512MB",threads=2)
run <- function(method,output) {
  invisible(capture.output(suppressMessages(calc_mod_diff(m,input_table="positions",output_table=output,
    cases=head(samples,reps),controls=tail(samples,reps),calc_type=method,loci_per_batch=250))))
}
for (method in c("log_reg","beta_bin")) {
  measure("workflow",method,"reference",function() testthat::with_mocked_bindings(.package="ModSeqR",
    .calc_diff_logreg=old$.calc_diff_logreg,.calc_diff_betabin=old$.calc_diff_betabin,run(method,"old")))
  measure("workflow",method,"optimized",function() run(method,"new"))
  d <- dbGetQuery(ModSeqR:::.get_con(m),'SELECT MAX(ABS(a.p_val-b.p_val)) AS p_difference,
    MAX(ABS(a.p_adjust-b.p_adjust)) AS bh_difference,
    COUNT(*) FILTER (WHERE (a.p_val < 0.05) != (b.p_val < 0.05)) AS p_decision_changes,
    COUNT(*) FILTER (WHERE (a.p_adjust < 0.05) != (b.p_adjust < 0.05)) AS bh_decision_changes FROM old a JOIN new b USING(chrom,start,"end")')
  print(d)
}
disconnect_mod_db(m);unlink(c(path,paste0(path,".scratch")),recursive=TRUE)
results <- do.call(rbind,results); print(results)
write.csv(results,args[3],row.names=FALSE)
