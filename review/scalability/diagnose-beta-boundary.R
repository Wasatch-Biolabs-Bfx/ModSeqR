# Reproduce false convergence in the current near-binomial fit.
# Usage: Rscript diagnose-beta-boundary.R FIXTURE_R OUTPUT_CSV
suppressPackageStartupMessages(library(ModSeqR))
a<-commandArgs(TRUE);z<-dget(a[1]);keep<-z$n>0;x<-z$x[keep];n<-z$n[keep];g<-z$group[keep]
pool<-sum(x)/sum(n);m<-mean(x/n);v<-var(x/n);depth<-mean(n)
phi<-min(.99,max(.01,(v-m*(1-m)/depth)/(m*(1-m)*(1-1/depth))))
rows<-list()
for(alt in c(FALSE,TRUE)){
 mu<-if(alt)tapply(x,g,sum)/tapply(n,g,sum) else pool
 start<-qlogis(c(mu,phi));lower<-qlogis(c(rep(1e-12,length(mu)),1e-6));upper<-qlogis(c(rep(1-1e-12,length(mu)),1-1e-6))
 fn<-function(par)ModSeqR:::bb_objective_cpp(x,n,g,par)$value
 gr<-function(par)ModSeqR:::bb_objective_cpp(x,n,g,par)$gradient
 for(factr in c(1e7,1e4,1e2)){
  fit<-optim(start,fn,gr,method='L-BFGS-B',lower=lower,upper=upper,control=list(factr=factr,pgtol=1e-7,maxit=200))
  rows[[length(rows)+1]]<-data.frame(alternative=alt,factr=factr,value=fit$value,
   mu_case=plogis(fit$par[1]),mu_control=if(alt)plogis(fit$par[2]) else plogis(fit$par[1]),
   phi=plogis(tail(fit$par,1)),max_abs_gradient=max(abs(gr(fit$par))),convergence=fit$convergence,message=fit$message)
 }
}
write.csv(do.call(rbind,rows),a[2],row.names=FALSE)
