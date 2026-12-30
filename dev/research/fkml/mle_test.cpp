#include <cppunivariate/distributions/fkml/search.hpp>

#include <initializer_list>

namespace fkml = cppunivariate::fkml;

static fkml::FitResult run(std::initializer_list<double> x, double a=NAN, double b=NAN,
                           int budget=5000) {
  return fkml::search_free_affine({x.begin(),x.size()},1e-6,budget,a,b);
}
int main() {
  namespace dist = cppunivariate::distributions;
  const double shapes[]={-1,-.5,-1e-320,0,1e-320,.14,.5,.99,1};
  for (double a : shapes) for (double b : shapes)
    for (double u : {1e-8,.01,.3,.5,.9,1-1e-9}) {
      const double x=dist::qfkml(u,1,2,a,b);
      const double ref=dist::dfkml(x,1,2,a,b,true);
      const double trial=fkml::fit_detail::trial_log_density(x,1,2,a,b);
      if (!std::isfinite(ref) ||
          !(std::abs(trial-ref)<=5e-11*std::max(1.,std::abs(ref)))) return 100;
    }
  typedef fkml::FitStatus Status;
  if (run({}).status!=Status::invalid || run({1,NAN}).status!=Status::invalid ||
      run({0,1},-2).status!=Status::invalid) return 1;
  if (run({1,1,2}).status!=Status::unbounded ||
      run({2},.5,.5).status!=Status::unbounded) return 2;
  if (run({0,0,1,3}).status!=Status::unresolved ||
      run({1,1,2},-1).status!=Status::unbounded ||
      run({1,1,2},0,0).status!=Status::uncertified ||
      run({1,1,2},0,-.5).status!=Status::unresolved) return 3;
  const auto pair=run({1,3,1,3});
  if (pair.status!=Status::exact_uniform || pair.mu!=2 || pair.sigma!=1 ||
      pair.a!=1 || pair.b!=1 || !outcome(pair).certified) return 4;
  const auto exhausted=run({0,1,3},NAN,NAN,2);
  if (exhausted.status!=Status::budget || exhausted.evaluations!=2 ||
      !std::isnan(exhausted.loglik)) return 5;
  const auto rounded=run({1,std::nextafter(1.,2.)});
  if (rounded.status!=Status::uncertified || outcome(rounded).certified) return 6;
  const auto logistic=run({-2,-1,0,1,2},0,0);
  if (logistic.status!=Status::uncertified || std::abs(logistic.mu)>1e-5 ||
      logistic.a!=0 || logistic.b!=0) return 7;
  double score=-5;
  for (double y : {-2.,-1.,0.,1.,2.}) {
    const double z=(y-logistic.mu)/logistic.sigma;
    score+=z*std::tanh(z/2);
  }
  if (std::abs(score)>1e-5) return 14;
  const auto left=run({0,.1,.2,.5,2},1,0);
  const auto right=run({-2,-.5,-.2,-.1,0},0,1);
  if (left.status!=Status::uncertified || right.status!=Status::uncertified ||
      left.mu!=left.sigma || right.mu!=-right.sigma ||
      std::abs(left.loglik-right.loglik)>1e-10) return 8;
  const auto sample={0.,.1,.2,.5,2.};
  const auto result=run(sample);
  if (result.status!=Status::uncertified || result.loglik<left.loglik-1e-7 ||
      outcome(result).uniqueness_known) return 9;
  long double ll=0;
  for (double y : sample)
    ll+=cppunivariate::distributions::dfkml(y,result.mu,result.sigma,result.a,result.b,true);
  if (result.loglik!=static_cast<double>(ll)) return 10;
  const auto held=run(sample,1);
  if (held.status!=Status::uncertified || held.a!=1 || held.loglik<left.loglik-1e-7)
    return 11;
  // TASK-276's finite secondary peak must lose to the uniform candidate.
  const auto separated={0.,1e-14,1-1e-14,1.};
  const auto corner=run(separated,1,-1);
  const auto global=run(separated);
  if (corner.status!=Status::uncertified || global.status!=Status::exact_uniform ||
      corner.loglik<std::log(.25)-1e-7 || global.loglik<0 ||
      global.loglik<=corner.loglik) return 12;
  // TASK-241's symmetric heavy-tailed sample has two reflected modes.
  const auto modes=run({-1.0001,-.9999,.9999,1.0001},-1,-1);
  if (modes.status!=Status::uncertified || std::abs(modes.mu)<.9 ||
      outcome(modes).uniqueness_known) return 13;
  // A separated cluster can exhaust the work cap. Never return a stale fit.
  const auto stress=run({-1.,0.,1e-6,2e-6,3e-6,1.});
  if (stress.status==Status::budget) {
    if (stress.evaluations!=5000 || !std::isnan(stress.loglik)) return 15;
  } else if (stress.status!=Status::uncertified || !std::isfinite(stress.loglik)) return 16;
  const auto grid=run({2,1,3,0,4},NAN,NAN,2);
  const auto skew=run({0,1,1,1,3,3},1);
  const auto just_inside=run({0,1,64,64});
  const auto outside=run({0,std::nextafter(1.,2.),64,64},NAN,NAN,2);
  if (grid.status!=Status::exact_uniform || grid.mu!=2 || grid.sigma!=2 ||
      skew.status!=Status::exact_uniform || just_inside.status!=Status::exact_uniform ||
      outside.status!=Status::budget) return 17;
  return 0;
}
