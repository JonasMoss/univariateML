#include <cppunivariate/distributions/fkml/restricted.hpp>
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
  const auto scalar_status=std::numeric_limits<long double>::is_iec559 &&
      std::numeric_limits<long double>::digits>=64 ? Status::certified : Status::uncertified;
  const auto contact=run({.1,.5},{{},1.,1.,0.});
  if (contact.status!=scalar_status || contact.mu!=std::nextafter(1.1,0.)) return 66;
  const auto loc=run({-2.,-1.,0.,1.,2.},{{},1.,0.,0.});
  if (loc.status!=scalar_status || std::abs(loc.mu)>1e-6) return 67;
  const auto scale=run({-2.,-1.,0.,1.,2.},{0.,{},0.,0.});
  if (scale.status!=scalar_status || std::abs(scale.sigma-.8644)>.01) return 68;
  const auto radius=run({-2.,3.},{1.,{},1.,1.});
  if (radius.status!=Status::exact_uniform || radius.sigma!=3) return 69;
  const auto x={-2.,-1.,0.,1.,2.};
  for (double a : {0.,.14,.5,.75,1.}) for (double b : {0.,.14,.5,.75,1.}) {
    if (a==1 && b==1) continue;
    for (bool free_scale : {true,false}) {
      fkml::Holds h{{},{},a,b};
      if (free_scale) h.mu=.1;
      else h.sigma=2.1;
      const auto f=fkml::fit_restricted({x.begin(),x.size()},h,1e-10);
      if (f.status!=scalar_status || outcome(f).certified!=(scalar_status==Status::certified) ||
          !std::isfinite(f.loglik) || f.evaluations>5000) return 70;
    }
  }
  const auto joint={-2.,-1.,-.25,0.,.5,1.,3.};
  for (double a : {0.,.14,.5,.75,1.}) for (double b : {0.,.14,.5,.75,1.}) {
    if (a==1 && b==1) continue;
    const auto f=fkml::fit_restricted({joint.begin(),joint.size()},{{},{},a,b},1e-10);
    if (f.status!=scalar_status || f.evaluations>5000 || f.a!=a || f.b!=b ||
        !std::isfinite(f.loglik)) return 74;
    if (outcome(f).certified && (!outcome(f).unique ||
        !fkml::holds_detail::within(-2,f.mu,f.sigma,a) ||
        !fkml::holds_detail::within(-3,-f.mu,f.sigma,b))) return 75;
  }
  for (const auto& h : {fkml::Holds{{},{},0,0},fkml::Holds{{},{},1,.25}}) {
    const auto too_precise=fkml::fit_restricted({joint.begin(),joint.size()},h,1e-20);
    if (outcome(too_precise).certified) return 76;
  }
  const auto narrow=fkml::fit_restricted({x.begin(),x.size()},{0.,{},0.,0.},1e-20);
  if (outcome(narrow).certified) return 71;
  if (scalar_status==Status::certified) {
    if (std::abs(scale.sigma-.8645457843782644)>1e-10) return 72;
    const double s=scale.sigma;
    const auto score=[](double t) {
      return 5-2*(std::tanh(.5/t)+2*std::tanh(1/t))/t;
    };
    if (!(score(s-1e-10)<0 && score(s+1e-10)>0)) return 73;
  }
  const double nearly_half=.500000005;
  if (std::abs(fkml::fit_detail::uniform_loglik(5000000,nearly_half)+
               5000000*std::log1p(2*nearly_half-1))>1e-14) return 77;
  if (!std::isfinite(fkml::fit_detail::uniform_loglik(
      2,std::numeric_limits<double>::max()))) return 78;
  std::vector<double> y(25,0);
  y[11]=0x1p-9; y[12]=1;
  std::fill(y.begin()+13,y.end(),0x1p40);
  const cppunivariate::span data{y.data(),y.size()};
  if (!fkml::global_corner::separated(y)) return 79;
  if (scalar_status==Status::certified) {
    const auto f=fkml::fit_restricted(data,{{},{},1,{}},1e-10,59);
    if (f.status!=Status::certified || f.evaluations!=59 || f.b!=-1 ||
        !outcome(f).unique || f.mu!=f.sigma) return 80;
    if (fkml::fit_restricted(data,{},1e-25,59).status!=Status::budget) return 81;
  }
  if (fkml::global_corner::check(data,{{},{},0,{}},1e-6,100) ||
      fkml::global_corner::check(data,{},1e-6,58)) return 82;
  y[11]=std::nextafter(y[11],1.);
  if (fkml::global_corner::separated(y)) return 83;
  y[11]=0;
  for (int j=0;j<12;++j) y[13+j]=std::ldexp(128.,j);
  if (!fkml::global_corner::separated(y)) return 85;
  y[18]=std::nextafter(y[18],0.);
  if (fkml::global_corner::separated(y)) return 84;
  std::vector<double> wide(51,0);
  std::fill(wide.begin()+1,wide.begin()+17,0x1p-9);
  wide[25]=1;
  std::fill(wide.begin()+26,wide.end(),0x1p31);
  if (!fkml::global_corner::separated(wide)) return 86;
  wide[17]=std::numeric_limits<double>::denorm_min();
  std::sort(wide.begin(),wide.end());
  if (fkml::global_corner::separated(wide)) return 87;
  return 0;
}
