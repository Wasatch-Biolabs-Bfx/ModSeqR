# Independent R optimizer/GLM/t-test checks on retained simulation examples.
# Usage: Rscript validate-calibration-reference.R CALIBRATION_DIRECTORY
suppressPackageStartupMessages(library(ModSeqR))
a<-commandArgs(TRUE);root<-a[1]
ll<-function(x,n,mu,phi){alpha<-mu*(1-phi)/phi;beta<-(1-mu)*(1-phi)/phi
 if(phi>=1e-3)return(sum(lchoose(n,x)+lbeta(x+alpha,n-x+beta)-lbeta(alpha,beta)))
 # Near the binomial boundary, avoid cancellation of large log-beta terms.
 sum(vapply(seq_along(x),function(i){
  rising<-function(size,scale)if(size==0)0 else sum(log1p(seq.int(0,size-1)/scale))
  dbinom(x[i],n[i],mu,log=TRUE)+rising(x[i],alpha)+rising(n[i]-x[i],beta)-rising(n[i],alpha+beta)
 },numeric(1)))
}
fit_reference<-function(x,n,group,alt){
 keep<-n>0;x<-x[keep];n<-n[keep];group<-group[keep]
 mu<-if(alt)tapply(x,group,sum)/tapply(n,group,sum) else sum(x)/sum(n)
 objective<-function(par){p<-plogis(par);means<-if(alt)p[1:2] else rep(p[1],2);phi<-tail(p,1)
  -sum(vapply(0:1,function(g)ll(x[group==g],n[group==g],means[g+1],phi),numeric(1)))}
 fits<-lapply(c(1e-6,.01,.1,.5),function(phi)nlminb(qlogis(c(pmin(.999,pmax(.001,mu)),phi)),objective,
  lower=qlogis(c(rep(1e-12,length(mu)),1e-6)),upper=qlogis(c(rep(1-1e-12,length(mu)),1-1e-6)),
  control=list(rel.tol=1e-11,x.tol=1e-9,iter.max=600,eval.max=1200)))
 valid<-vapply(fits,function(f)f$convergence==0,logical(1));if(!any(valid))return(list(value=NA_real_,converged=FALSE))
 list(value=min(vapply(fits[valid],`[[`,numeric(1),'objective')),converged=TRUE)
}
rows<-list()
for(file in sort(list.files(root,pattern='^scenario-.*rds$',full.names=TRUE))){
 z<-readRDS(file);r<-z$reference;ncase<-z$scenario$n_group;group<-rep(0:1,each=ncase)
 # Two null, two alternative and (if present) one flagged example per scenario.
 picks<-unique(c(1:2,11:12,if(ncol(r$x)>20)21L))
 for(j in picks){
  x<-r$x[,j];n<-r$n[,j];idx<-r$index[j]
  null<-fit_reference(x,n,group,FALSE);alt<-fit_reference(x,n,group,TRUE)
  refp<-if(null$converged&&alt$converged)pchisq(max(0,2*(null$value-alt$value)),1,lower.tail=FALSE) else NA_real_
  keep<-n>0;fit<-glm(cbind(x,n-x)~group,family=binomial(),subset=keep,control=glm.control(epsilon=1e-12,maxit=100))
  glmp<-pchisq(max(0,fit$null.deviance-fit$deviance),1,lower.tail=FALSE)
  tp<-t.test(x[group==0&keep]/n[group==0&keep],x[group==1&keep]/n[group==1&keep])$p.value
  rows[[length(rows)+1]]<-data.frame(scenario=z$scenario$scenario,locus=idx,fit_status=z$fit_status[idx],
   beta_p=z$p_beta[idx],reference_p=refp,beta_error=abs(z$p_beta[idx]-refp),
   logistic_error=abs(z$p_logistic[idx]-glmp),welch_error=abs(z$p_welch[idx]-tp),
   reference_converged=null$converged&&alt$converged)
 }
 message('Reference scenario ',z$scenario$scenario,' complete')
}
result<-do.call(rbind,rows)
write.csv(result,file.path(root,'reference-validation.csv'),row.names=FALSE)
stopifnot(all(result$logistic_error<1e-8),all(result$welch_error<1e-10))
# Near the binomial boundary, subtraction of large log-beta terms limits this
# independent reference's precision. Retain errors and failures for inspection.
stable<-result$fit_status=='ok' & result$reference_converged
stopifnot(any(stable),max(result$beta_error[stable],na.rm=TRUE)<1e-4)
message('PASS: GLM, Welch and interior beta-binomial comparisons. Inspect boundary discrepancies and unresolved reference fits in the CSV.')
