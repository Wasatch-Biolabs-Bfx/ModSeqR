#include <Rcpp.h>
#include <R_ext/Applic.h>
#include <R_ext/Memory.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <vector>

namespace {
struct Observation { double x, n, constant; int group; };
struct Likelihood {
  const std::vector<Observation>& data;
  bool alternative;
  bool cached = false;
  std::array<double, 3> last, gradient;
  double value;
  Likelihood(const std::vector<Observation>& d, bool alt): data(d), alternative(alt) {}
  void evaluate(int dim, const double* par) {
    if (cached && std::equal(par, par + dim, last.begin())) return;
    std::copy(par, par + dim, last.begin()); cached = true;
    gradient.fill(0); value = 0;
    double mu[2] = {R::plogis(par[0], 0, 1, true, false), 0};
    mu[1] = alternative ? R::plogis(par[1], 0, 1, true, false) : mu[0];
    double phi = R::plogis(par[dim-1], 0, 1, true, false);
    double t = (1-phi)/phi, a[2], b[2], base[2], da[2], db[2];
    double dt = R::digamma(t);
    for (int g=0; g<2; ++g) {
      a[g]=mu[g]*t; b[g]=(1-mu[g])*t;
      base[g]=R::lbeta(a[g],b[g]);
      da[g]=R::digamma(a[g]); db[g]=R::digamma(b[g]);
    }
    for (const auto& o : data) {
      int g=o.group;
      value -= o.constant + R::lbeta(o.x+a[g],o.n-o.x+b[g])-base[g];
      double common=dt-R::digamma(o.n+t);
      double ga=R::digamma(o.x+a[g])-da[g]+common;
      double gb=R::digamma(o.n-o.x+b[g])-db[g]+common;
      gradient[alternative ? g : 0] -= t*(ga-gb)*mu[g]*(1-mu[g]);
      gradient[dim-1] += t*(mu[g]*ga+(1-mu[g])*gb);
    }
  }
};
double objective(int dim, double* par, void* ptr) {
  Likelihood& l=*static_cast<Likelihood*>(ptr); l.evaluate(dim,par); return l.value;
}
void derivative(int dim, double* par, double* out, void* ptr) {
  Likelihood& l=*static_cast<Likelihood*>(ptr); l.evaluate(dim,par);
  std::copy(l.gradient.begin(),l.gradient.begin()+dim,out);
}
struct Fit { std::array<double,3> par; double value; int code; };
double logit(double p) { return std::log(p)-std::log1p(-p); }
double clip(double p, double lo, double hi) { return std::max(lo,std::min(hi,p)); }
Fit fit(const std::vector<Observation>& data, bool alt, std::array<double,3> start, int maxit) {
  int dim=alt ? 3 : 2;
  double lower[3], upper[3]; int bounds[3]={2,2,2};
  for (int j=0;j<dim;++j) {
    double eps=j==dim-1 ? 1e-6 : 1e-12;
    lower[j]=logit(eps); upper[j]=logit(1-eps);
    start[j]=clip(start[j],lower[j],upper[j]);
  }
  Likelihood l(data,alt); Fit result; result.par=start;
  int fncount=0, grcount=0; char message[60];
  // lbfgsb uses R's transient allocation arena. Release each fit's workspace
  // immediately, rather than retaining all loci's workspaces until .Call ends.
  const void* arena=vmaxget();
  Rcpp::unwindProtect([&]() -> SEXP {
    lbfgsb(dim,5,result.par.data(),lower,upper,bounds,&result.value,
      objective,derivative,&result.code,&l,1e7,1e-7,&fncount,&grcount,maxit,message,0,10);
    return R_NilValue;
  });
  vmaxset(arena);
  return result;
}
}

// Internal likelihood/gradient entry point for independent numerical checks.
// [[Rcpp::export]]
Rcpp::List bb_objective_cpp(Rcpp::NumericVector x, Rcpp::NumericVector n,
                           Rcpp::IntegerVector group, Rcpp::NumericVector par) {
  if (x.size()!=n.size() || x.size()!=group.size() || (par.size()!=2 && par.size()!=3))
    Rcpp::stop("Invalid likelihood dimensions.");
  std::vector<Observation> data;
  for (R_xlen_t i=0;i<x.size();++i) {
    if (!std::isfinite(x[i]) || !std::isfinite(n[i]) || n[i]<0 || x[i]<0 || x[i]>n[i] ||
        (group[i]!=0 && group[i]!=1)) Rcpp::stop("Invalid likelihood observations.");
    data.push_back({x[i],n[i],R::lchoose(n[i],x[i]),group[i]});
  }
  Likelihood l(data,par.size()==3); l.evaluate(par.size(),par.begin());
  return Rcpp::List::create(Rcpp::Named("value")=l.value,
    Rcpp::Named("gradient")=Rcpp::NumericVector(l.gradient.begin(),l.gradient.begin()+par.size()));
}

// offsets are zero-based boundaries of contiguous, complete loci.
// [[Rcpp::export]]
Rcpp::DataFrame bb_batch_cpp(Rcpp::NumericVector x, Rcpp::NumericVector n,
                            Rcpp::IntegerVector group, Rcpp::IntegerVector offsets,
                            int maxit = 200) {
  if (x.size()!=n.size() || x.size()!=group.size() || offsets.size()<1 || offsets[0]!=0 ||
      offsets[offsets.size()-1]!=x.size() || maxit<1) Rcpp::stop("Invalid batch dimensions.");
  int loci=offsets.size()-1;
  Rcpp::NumericVector sc(loci), st(loci), nc(loci), nt(loci), xc(loci), xt(loci),
    fc(loci), ft(loci), effect(loci,NA_REAL), phi(loci,NA_REAL), p(loci,NA_REAL), stat(loci,NA_REAL);
  Rcpp::IntegerVector null_code(loci,NA_INTEGER), alt_code(loci,NA_INTEGER);
  Rcpp::CharacterVector status(loci);
  std::vector<Observation> data;
  for (int k=0;k<loci;++k) {
    Rcpp::checkUserInterrupt(); data.clear();
    if (offsets[k]<0 || offsets[k+1]<offsets[k] || offsets[k+1]>x.size())
      Rcpp::stop("Invalid batch offsets.");
    bool invalid=false;
    double count[2]={0,0}, depth[2]={0,0}, modified[2]={0,0}, fractions[2]={0,0};
    for (int i=offsets[k];i<offsets[k+1];++i) {
      int g=group[i];
      if (g!=0 && g!=1) Rcpp::stop("Groups must be encoded as 0 or 1.");
      count[g]++;
      if (!std::isfinite(n[i]) || !std::isfinite(x[i]) || n[i]<0 || x[i]<0 || x[i]>n[i] ||
          n[i]!=std::floor(n[i]) || x[i]!=std::floor(x[i])) { invalid=true; continue; }
      depth[g]+=n[i]; modified[g]+=x[i]; fractions[g]+=x[i]/std::max(n[i],1.0);
      if (n[i]>0) data.push_back({x[i],n[i],R::lchoose(n[i],x[i]),g});
    }
    sc[k]=count[0]; st[k]=count[1]; nc[k]=depth[0]; nt[k]=depth[1];
    xc[k]=modified[0]; xt[k]=modified[1];
    fc[k]=count[0]>0 ? fractions[0]/count[0] : NA_REAL;
    ft[k]=count[1]>0 ? fractions[1]/count[1] : NA_REAL;
    if (invalid) {
      nc[k]=nt[k]=xc[k]=xt[k]=fc[k]=ft[k]=NA_REAL;
      status[k]="invalid_counts"; continue;
    }
    if (depth[0]==0 || depth[1]==0) { status[k]="missing_group"; continue; }
    double pooled=(modified[0]+modified[1])/(depth[0]+depth[1]);
    if (pooled==0 || pooled==1) {
      status[k]="constant"; effect[k]=0; p[k]=1; stat[k]=0; continue;
    }
    double mean=0, variance=0, mean_depth=0;
    for (const auto& o:data) { mean+=o.x/o.n; mean_depth+=o.n; }
    mean/=data.size(); mean_depth/=data.size();
    for (const auto& o:data) variance+=std::pow(o.x/o.n-mean,2);
    variance/=std::max(static_cast<int>(data.size())-1,1);
    double start_phi=0.01;
    if (variance>0 && mean>0 && mean<1 && mean_depth>1)
      start_phi=clip((variance-mean*(1-mean)/mean_depth)/(mean*(1-mean)*(1-1/mean_depth)),0.01,0.99);
    Fit nullfit=fit(data,false,{{logit(clip(pooled,0.001,0.999)),logit(start_phi),0}},maxit);
    Fit altfit=fit(data,true,{{logit(clip(modified[0]/depth[0],0.001,0.999)),
      logit(clip(modified[1]/depth[1],0.001,0.999)),logit(start_phi)}},maxit);
    // Retry a failed/non-nested alternative from the fitted nested null.
    if (nullfit.code==0 && (altfit.code!=0 || altfit.value>nullfit.value+1e-7)) {
      Fit retry=fit(data,true,{{nullfit.par[0],nullfit.par[0],nullfit.par[1]}},maxit);
      if (retry.code==0 && (altfit.code!=0 || retry.value<altfit.value)) altfit=retry;
    }
    null_code[k]=nullfit.code; alt_code[k]=altfit.code;
    if (nullfit.code!=0 || altfit.code!=0 || !std::isfinite(nullfit.value) || !std::isfinite(altfit.value)) {
      status[k]="nonconverged"; continue;
    }
    if (altfit.value>nullfit.value+1e-7) { status[k]="non_nested"; continue; }
    effect[k]=R::plogis(altfit.par[0],0,1,true,false)-R::plogis(altfit.par[1],0,1,true,false);
    phi[k]=R::plogis(altfit.par[2],0,1,true,false);
    stat[k]=std::max(0.0,2*(nullfit.value-altfit.value));
    p[k]=R::pchisq(stat[k],1,false,false);
    status[k]=(phi[k]<=1.0001e-6 || phi[k]>=1-1.0001e-6) ? "boundary" : "ok";
  }
  return Rcpp::DataFrame::create(Rcpp::Named("num_samples_case")=sc,
    Rcpp::Named("num_samples_control")=st,Rcpp::Named("num_calls_case")=nc,
    Rcpp::Named("num_calls_control")=nt,Rcpp::Named("mod_counts_case")=xc,
    Rcpp::Named("mod_counts_control")=xt,Rcpp::Named("mod_frac_case")=fc,
    Rcpp::Named("mod_frac_control")=ft,Rcpp::Named("meth_diff")=effect,
    Rcpp::Named("overdispersion")=phi,Rcpp::Named("p_val")=p,
    Rcpp::Named("lrt_stat")=stat,Rcpp::Named("fit_status")=status,
    Rcpp::Named("null_convergence")=null_code,Rcpp::Named("alt_convergence")=alt_code);
}
