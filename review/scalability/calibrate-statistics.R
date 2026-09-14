# Monte Carlo calibration, with independent loci within each simulated family.
# Usage: Rscript calibrate-statistics.R OUTPUT_DIRECTORY [families=100]
# This tests stated generating models, not assay-specific scientific validity.
suppressPackageStartupMessages(library(ModSeqR))
a<-commandArgs(TRUE);stopifnot(length(a)>=1);out<-a[1];families<-if(length(a)>1)as.integer(a[2]) else 100L
dir.create(out,recursive=TRUE,showWarnings=FALSE)
parameters<-list(version=2L,families=families,seed=202609140L)
pf<-file.path(out,'parameters.rds')
if(file.exists(pf))stopifnot(identical(readRDS(pf),parameters)) else saveRDS(parameters,pf)
grid<-expand.grid(n_group=c(20L,200L),phi=c(0,.05,.2),depth=c(10,50),stringsAsFactors=FALSE)
grid$model<-'beta_binomial';grid$phi_control<-grid$phi;grid$depth_control<-grid$depth
extra<-data.frame(n_group=200L,phi=c(.02,.05,.05),depth=c(50,50,50),model=c('unequal_dispersion_coverage','correlated_calls','informative_coverage'),phi_control=c(.2,.05,.05),depth_control=c(10,50,50))
grid<-rbind(grid,extra);grid$scenario<-seq_len(nrow(grid));write.csv(grid,file.path(out,'scenarios.csv'),row.names=FALSE)
ci<-function(k,n){if(n==0)return(c(NA_real_,NA_real_));as.numeric(binom.test(k,n)$conf.int)}
for(i in seq_len(nrow(grid))){
 s<-grid[i,];path<-file.path(out,sprintf('scenario-%02d.rds',i));if(file.exists(path))next
 set.seed(202609140L+i);ns<-2*s$n_group;nl<-families*350L
 family<-rep(seq_len(families),each=350L);effect<-rep(c(rep(0,250),rep(.05,50),rep(.1,50)),families)
 mu<-sample(c(.05,.2,.5,.8,.95),nl,TRUE);mu[effect>0]<-sample(c(.2,.5,.8),sum(effect>0),TRUE)
 delta<-effect*sample(c(-1,1),nl,TRUE)
 means<-matrix(rep(mu,each=ns),nrow=ns);means[seq_len(s$n_group),]<-rep(mu+delta,each=s$n_group)
 phi<-rep(c(rep(s$phi,s$n_group),rep(s$phi_control,s$n_group)),nl)
 prob<-as.vector(means);over<-phi>0;prob[over]<-rbeta(sum(over),prob[over]*(1/phi[over]-1),(1-prob[over])*(1/phi[over]-1))
 depths<-rep(c(rep(s$depth,s$n_group),rep(s$depth_control,s$n_group)),nl)*rlnorm(ns*nl,-.4^2/2,.4)
 if(s$model=='informative_coverage'){
  # Opposing dependence of coverage on methylation despite equal marginal null means.
  direction<-rep(c(rep(1,s$n_group),rep(-1,s$n_group)),nl)
  depths<-depths*exp(direction*2*(prob-.5))
 }
 counts<-rnbinom(ns*nl,mu=depths,size=8);counts[runif(length(counts))<.1]<-0
 if(s$model=='correlated_calls'){
  units<-pmax(1,floor(counts/5));units[counts==0]<-0
  x<-rbinom(length(counts),units,prob)*5;counts<-units*5
 } else x<-rbinom(length(counts),counts,prob)
 group<-rep(c(rep(0L,s$n_group),rep(1L,s$n_group)),nl)
 fits<-vector('list',ceiling(nl/500));t<-proc.time()[['elapsed']]
 for(lo in seq(1,nl,by=500)){
  hi<-min(nl,lo+499);idx<-seq((lo-1)*ns+1,hi*ns)
  fits[[1+(lo-1)%/%500]]<-ModSeqR:::bb_batch_cpp(x[idx],counts[idx],group[idx],as.integer(seq(0,length(idx),by=ns)))
 }
 bb<-do.call(rbind,fits);bb_seconds<-proc.time()[['elapsed']]-t
 xm<-matrix(x,nrow=ns);nm<-matrix(counts,nrow=ns);case<-seq_len(s$n_group);control<-seq.int(s$n_group+1,ns)
 pooled<-ModSeqR:::.binomial_group_lrt(colSums(xm[case,,drop=FALSE]),colSums(nm[case,,drop=FALSE]),colSums(xm[control,,drop=FALSE]),colSums(nm[control,,drop=FALSE]))
 frac<-xm/nm;frac[nm==0]<-NA_real_
 moments<-function(idx){y<-frac[idx,,drop=FALSE];count<-colSums(is.finite(y));avg<-colMeans(y,na.rm=TRUE)
  variance<-colSums((y-rep(avg,each=length(idx)))^2,na.rm=TRUE)/(count-1)
  list(n=count,mean=avg,v=variance/count)}
 mc<-moments(case);mt<-moments(control);variance<-mc$v+mt$v
 df<-variance^2/(mc$v^2/(mc$n-1)+mt$v^2/(mt$n-1))
 welch<-2*pt(-abs((mc$mean-mt$mean)/sqrt(variance)),df)
 selected<-unique(c(1:10,251:260,head(which(!is.finite(bb$p_val)),10)))
 saveRDS(list(scenario=s,family=family,effect=effect,p_beta=bb$p_val,p_logistic=pooled,
  p_welch=welch,reference=list(index=selected,x=xm[,selected],n=nm[,selected],beta=bb[selected,]),
  fit_status=bb$fit_status,estimated_phi=bb$overdispersion,beta_seconds=bb_seconds),path)
 message('Scenario ',i,'/',nrow(grid),' complete: ',s$model,', ',s$n_group,' per group; ',round(bb_seconds,1),' s fitting; failures=',sum(!is.finite(bb$p_val)))
}
results<-list();family_results<-list();statuses<-list()
for(i in grid$scenario){
 z<-readRDS(file.path(out,sprintf('scenario-%02d.rds',i)));null<-z$effect==0
 statuses[[i]]<-data.frame(scenario=i,as.data.frame(table(z$fit_status)),row.names=NULL)
 for(method in c('beta','logistic','welch')){
  p<-z[[paste0('p_',method)]];reject<-is.finite(p)&p<.05
  adj<-rep(NA_real_,length(p));for(f in unique(z$family)){idx<-which(z$family==f);adj[idx]<-p.adjust(p[idx],'BH')}
  bh<-is.finite(adj)&adj<.05
  fr<-do.call(rbind,lapply(unique(z$family),function(f){k<-z$family==f;fp<-sum(bh&null&k);tp<-sum(bh&!null&k)
   data.frame(scenario=i,method=method,family=f,false_discoveries=fp,true_discoveries=tp,fdp=fp/max(1,fp+tp),power=tp/sum(!null&k))}))
  limits<-ci(sum(reject&null),sum(null))
  results[[length(results)+1]]<-data.frame(scenario=i,method=method,null_loci=sum(null),alternative_loci=sum(!null),
   failed=sum(!is.finite(p)),null_rejection_05=mean(reject[null]),null_ci_low=limits[1],null_ci_high=limits[2],
   null_rejection_01=mean(is.finite(p[null])&p[null]<.01),power_05=mean(reject[z$effect==.05]),power_10=mean(reject[z$effect==.1]),
   bh_mean_fdp=mean(fr$fdp),bh_fdp_se=sd(fr$fdp)/sqrt(nrow(fr)),bh_power=mean(fr$power),beta_fit_seconds=z$beta_seconds)
  family_results[[length(family_results)+1]]<-fr
 }
}
write.csv(do.call(rbind,results),file.path(out,'calibration.csv'),row.names=FALSE)
write.csv(do.call(rbind,family_results),file.path(out,'calibration-families.csv'),row.names=FALSE)
write.csv(do.call(rbind,statuses),file.path(out,'fit-status.csv'),row.names=FALSE)
