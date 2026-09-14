# Usage: Rscript plot-calibration.R CALIBRATION_DIRECTORY OUTPUT_PNG
a<-commandArgs(TRUE);r<-read.csv(file.path(a[1],'calibration.csv'));s<-read.csv(file.path(a[1],'scenarios.csv'))
d<-merge(r,s,by='scenario');colors<-c(beta='#176B87',logistic='#C74936',welch='#597B35')
labels<-c(beta='Beta-binomial',logistic='Pooled logistic',welch='Donor Welch')
png(a[2],width=1800,height=1300,res=180)
par(mfrow=c(2,2),mar=c(5.6,4.5,3,1),oma=c(0,0,2,0),las=1)
panel<-function(n){
 q<-d[d$model=='beta_binomial'&d$n_group==n,];ids<-sort(unique(q$scenario));xlabels<-vapply(ids,function(i){z<-s[s$scenario==i,];paste0(z$phi,' / ',z$depth)},character(1))
 plot(NA,xlim=c(.6,length(ids)+.4),ylim=c(0,.7),xaxt='n',xlab='',ylab='Null rejection rate',main=paste(n,'vs',n,'— matched model'))
 abline(h=.05,lty=2,col='gray35');axis(1,at=seq_along(ids),labels=xlabels,las=2,cex.axis=.8);mtext('Dispersion / mean coverage',1,4.4)
 for(j in seq_along(colors)){m<-names(colors)[j];z<-q[q$method==m,];z<-z[match(ids,z$scenario),];x<-seq_along(ids)+(j-2)*.14
  arrows(x,z$null_ci_low,x,z$null_ci_high,angle=90,code=3,length=.025,col=colors[j]);points(x,z$null_rejection_05,pch=16,col=colors[j])}
 legend('topleft',legend=labels,col=colors,pch=16,bty='n',cex=.8)
}
panel(20);panel(200)
q<-d[d$model!='beta_binomial',];ids<-sort(unique(q$scenario))
plot(NA,xlim=c(.5,3.5),ylim=c(0,.9),xaxt='n',xlab='',ylab='Null rejection rate',main='200 vs 200 — assumption stress tests')
axis(1,at=1:3,labels=c('Unequal dispersion\nand coverage','Correlated calls','Informative coverage'),cex.axis=.75)
abline(h=.05,lty=2,col='gray35')
for(j in seq_along(colors)){z<-q[q$method==names(colors)[j],];z<-z[match(ids,z$scenario),];x<-1:3+(j-2)*.15
 arrows(x,z$null_ci_low,x,z$null_ci_high,angle=90,code=3,length=.025,col=colors[j]);points(x,z$null_rejection_05,pch=16,col=colors[j])}
q<-d[d$model=='beta_binomial'&d$phi==.05&d$depth==50,]
# Use explicit indexing so row ordering from merge cannot change the comparison.
v<-sapply(c(20,200),function(n)vapply(names(colors),function(m)q$power_05[q$n_group==n&q$method==m],numeric(1)))
barplot(v,beside=TRUE,col=colors,ylim=c(0,1),names.arg=c('20 vs 20','200 vs 200'),ylab='Unadjusted power',main='5-point effects; dispersion 0.05, coverage 50')
legend('topleft',legend=labels,fill=colors,bty='n',cex=.8)
mtext('Calibration: 100 simulated experiments per scenario; nominal alpha = 0.05',outer=TRUE,cex=1.1)
dev.off()
