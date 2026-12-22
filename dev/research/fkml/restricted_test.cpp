#include "restricted.hpp"
#include <initializer_list>

namespace fkml = cppunivariate::fkml;
static fkml::FitResult run(std::initializer_list<double> x,const fkml::Holds& h,int maxit=5000) {
  return fkml::fit_restricted({x.begin(),x.size()},h,1e-6,maxit);
}
int main() {
  typedef fkml::FitStatus Status;
  const auto sample={-2.,-1.,0.,.2,1.,3.};
  for (int held=0;held<15;++held) {
    fkml::Holds h{};
    if (held&1) h.mu=.25;
    if (held&2) h.sigma=1;
    if (held&4) h.a=.25;
    if (held&8) h.b=-.25;
    const auto fit=run(sample,h);
    if (fit.status!=Status::uncertified || !std::isfinite(fit.loglik) ||
        fit.evaluations>5000 || outcome(fit).certified) return 1+held;
    if ((h.mu && fit.mu!=*h.mu) || (h.sigma && fit.sigma!=*h.sigma) ||
        (h.a && fit.a!=*h.a) || (h.b && fit.b!=*h.b)) return 21+held;
    long double ll=0;
    for (double y : sample)
      ll+=cppunivariate::distributions::dfkml(y,fit.mu,fit.sigma,fit.a,fit.b,true);
    if (fit.loglik!=static_cast<double>(ll)) return 41+held;
  }
  if (run(sample,{0.,1.,0.,0.}).status!=Status::invalid ||
      run(sample,{0.,1.,1.,{}}).status!=Status::infeasible ||
      run({0,0,1},{0.,{},{},{}}).status!=Status::unbounded ||
      run({0,0,1,2},{0.,{},{},{}}).status!=Status::unresolved ||
      run(sample,{0.,{},{},{}},1).status!=Status::budget) return 61;
  const auto plateau=run({0.,1.,2.},{{},2.,{},{}});
  if (plateau.status!=Status::uniform_interval || plateau.mu!=1 ||
      plateau.mu_lower!=0 || plateau.mu_upper!=2 || outcome(plateau).unique ||
      !outcome(plateau).certified) return 62;
  const auto single=run({0.,1.,2.},{{},1.,{},{}});
  if (single.status!=Status::exact_uniform || single.mu!=1 ||
      !outcome(single).unique) return 63;
  const auto thin=run({.1,.5},{{},1.,1.,1.});
  if (thin.mu_upper_error==0 || thin.status!=Status::uniform_interval) return 64;
  if (run({0.,0.},{{},1.,{},{}}).status!=Status::unresolved) return 65;
  const auto contact=run({.1,.5},{{},1.,1.,0.});
  if (contact.status!=Status::uncertified || contact.mu!=std::nextafter(1.1,0.)) return 66;
  const auto loc=run({-2.,-1.,0.,1.,2.},{{},1.,0.,0.});
  if (loc.status!=Status::uncertified || std::abs(loc.mu)>1e-6) return 67;
  const auto scale=run({-2.,-1.,0.,1.,2.},{0.,{},0.,0.});
  if (scale.status!=Status::uncertified || std::abs(scale.sigma-.8644)>.01) return 68;
  const auto radius=run({-2.,3.},{1.,{},1.,1.});
  if (radius.status!=Status::exact_uniform || radius.sigma!=3) return 69;
  return 0;
}
