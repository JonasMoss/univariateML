// Location-scale Student t, constrained to df >= 1.
#pragma once
#include "../../core/libm.hpp"
#include "../norm/dpqr.hpp"
#include "../unif/dpqr.hpp"
#include "../hnorm/dpqr.hpp"
#include "../lnorm/dpqr.hpp"
#include "../pareto/dpqr.hpp"
#include "../../core/outcome.hpp"
#include "../../core/work_budget.hpp"
#include "accuracy.hpp"
#include "certificate.hpp"
#include "wide_cauchy.hpp"
#include "location_certificate.hpp"
#include "shape_certificate.hpp"
#include "symmetry_certificate.hpp"
#include "signed_face_certificate.hpp"
#include "held_profile_certificate.hpp"
#include "../../core/face_compare.hpp"
#include "cppunivariate/core/constants.hpp"
#include "../../core/multistart.hpp"
#include "../../core/bfgs.hpp"
#include "../../core/span.hpp"
#include "../cauchy/mle.hpp"
#include "../norm/mle.hpp"
#include "../../special/special.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace cppunivariate {
inline constexpr double kLstDfLower = 1.0;

enum class LstStatus { Ok, BfgsFailure, InvalidStart, NoProposal, NormalBoundary, InvalidDf, Unbounded, ScaleBoundary, IterationFailure, CertificateBudget, CertificateTie, NumericalFailure, NonUniqueSymmetry, ShapeUnresolved };
struct LstResult {
  double mu, sigma, df, logLik;
  int iterations;
  LstStatus status; unsigned restricted = 0; StopDetail stop_detail{}; bool certified = true; bool accuracy_failure = false; bool singleton_proved = false;
};

// Coordinates are location, log(scale), log(df-1); fixed_df includes Cauchy.
struct LstCost {
  span x;
  double fixed_df = 0.0;
  bool exact_fixed = false;
  int dim() const { return fixed_df > 0.0 ? 2 : 3; }
  double operator()(const double *p) const {
    const double s = libm::exp(p[1]);
    const double df = fixed_df > 0.0 ? fixed_df : 1.0 + libm::exp(p[2]);
    if (!(s > 0.0) || !std::isfinite(s) || !std::isfinite(df) || (!exact_fixed && df > 1e7))
      return std::numeric_limits<double>::infinity();
    // Gamma ratio expansion avoids cancellation on the normal approach.
    const double c = cppunivariate::special::log_t_mode(df);
    double f = 0.0;
    for (double v : x) {
      const double z = (v - p[0]) / s;
      f += p[1] - c + 0.5 * (df + 1.0) * std::log1p(z * z / df);
    }
    return f;
  }
  void gradient(const double *p, double *g) const {
    const double s = libm::exp(p[1]);
    const double df = fixed_df > 0.0 ? fixed_df : 1.0 + libm::exp(p[2]);
    g[0] = g[1] = 0.0;
    if (dim() == 3) g[2] = 0.0;
    const double dc = df > 1e4 ? 0.25 / (df * df) :
      0.5 * (cppunivariate::special::digamma((df + 1.0) / 2.0) -
             cppunivariate::special::digamma(df / 2.0) - 1.0 / df);
    for (double v : x) {
      const double z = (v - p[0]) / s;
      const double r = z * z / (df + z * z);
      g[0] -= (df + 1.0) * z / (s * (df + z * z));
      g[1] += 1.0 - (df + 1.0) * r;
      if (dim() == 3)
        g[2] += (df - 1.0) * (-dc + 0.5 * std::log1p(z * z / df) -
                               0.5 * (df + 1.0) * r / df);
    }
  }
};

// Fixed-df EM: conditional normal weights, followed by their exact weighted
// location/scale M-step. Each update increases the observed likelihood.
// Strict mass inequality gives a regular attained fit for df >= 1.
inline LstResult lst_mle_fixed_df(span x, double df, double tol, int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
  const double nan = std::numeric_limits<double>::quiet_NaN();
  if (!std::isfinite(df) || df <= 0.0)
    return {nan,nan,df,nan,0,LstStatus::InvalidDf};
  const std::size_t n = x.size();
  if(n<2) {
    if(n==0||!std::isfinite(x[0]))return {nan,nan,df,nan,0,LstStatus::InvalidStart};
    LstResult unbounded{nan,nan,df,INFINITY,0,LstStatus::Unbounded};
    unbounded.stop_detail.loglik_lower=INFINITY;unbounded.stop_detail.loglik_upper=INFINITY;return unbounded;
  }
  std::vector<double> y;
  for (double v : x) {
    if (!std::isfinite(v)) return {nan,nan,df,nan,0,LstStatus::InvalidStart};
    y.push_back(v);
  }
  std::sort(y.begin(), y.end());
  std::size_t run = 0, largest = 0;
  double atom=y.front();
  for (std::size_t i = 0; i < n; ++i) {
    run = i && y[i] == y[i-1] ? run + 1 : 1;
    if(run>largest){largest=run;atom=y[i];}
  }
  // One fused subtraction preserves the sign at binary64 held shapes;
  // separately rounding df*(n-k) can manufacture an exact equality.
  const double exponent=libm::fma(df,static_cast<double>(n-largest),-static_cast<double>(largest));
  if(exponent<0) {
    LstResult unbounded{nan,nan,df,INFINITY,0,LstStatus::Unbounded};
    unbounded.stop_detail.loglik_lower=INFINITY;unbounded.stop_detail.loglik_upper=INFINITY;return unbounded;
  }
  if (exponent==0 && df>=1) {
    if (df == 1.0) {
      const auto r = fit_cauchy(x, tol, maxit);
      if(r.status==CauchyStatus::Ok) {
        // The balanced two-point Cauchy maximum is a curve. Rounding its
        // midpoint to an endpoint must not turn a non-maximizer into a fit.
        const auto left=t_cert_detail::I(r.mu)-y.front();
        const auto right=t_cert_detail::I(y.back())-r.mu;
        const auto exact_scale=t_cert_detail::root(left)*t_cert_detail::root(right);
        if(left.valid()&&right.valid()&&left.lo>0&&right.lo>0&&
           exact_scale.valid()&&exact_scale.lo>0&&
           exact_scale.hi-exact_scale.lo<=1e-6*exact_scale.mid()) {
          const double scale=exact_scale.mid(),point[2]={r.mu,std::log(scale)};
          const double ll=-LstCost{x,df,true}(point);
          if(std::isfinite(ll))return {r.mu,scale,df,ll,r.iterations,LstStatus::Ok};
        }
        const double point[2]={r.mu,std::log(r.scale)};
        const double ll=-LstCost{x,df,true}(point);
        LstResult failed{NAN,NAN,df,NAN,r.iterations,LstStatus::NumericalFailure};
        failed.stop_detail.loglik_upper=INFINITY;
        if(std::isfinite(ll)) {
          const double margin=256*std::numeric_limits<double>::epsilon()*n*(1+std::abs(ll));
          failed.stop_detail.candidates.push_back({{r.mu,r.scale,df},ll-margin,ll+margin,StopModel::Lst});
          failed.stop_detail.loglik_lower=ll-margin;
        }
        return failed;
      }
    }
    t_cert_detail::Sum logs;
    for(double value:y)if(value!=atom) {
      const double distance=std::abs(value-atom);
      const double ld=std::isfinite(distance)?std::log(distance):
        special::log_sum_exp(std::log(std::abs(value)),std::log(std::abs(atom)));
      const double allowance=t_cert_detail::eps*(1+std::abs(ld));
      logs.add({ld-allowance,ld+allowance});
    }
    const auto normalizer=t_cert_detail::gamma(df,0)-.5*std::log(2*pi);
    const auto limit=t_cert_detail::I(n)*normalizer+
      t_cert_detail::I(.5*(df+1))*static_cast<double>(n-largest)*t_cert_detail::log(t_cert_detail::I(df))-
      t_cert_detail::I(df+1)*logs.get();
    LstResult boundary{nan,nan,df,nan,0,LstStatus::ScaleBoundary};
    boundary.stop_detail.limit_coef={atom,df};boundary.stop_detail.limit_model=StopModel::TCollapsePath;
    if(!limit.valid()){boundary.status=LstStatus::NumericalFailure;boundary.stop_detail.loglik_upper=INFINITY;return boundary;}
    boundary.logLik=limit.mid();boundary.stop_detail.limit_loglik=limit.mid();
    boundary.stop_detail.loglik_lower=limit.lo;boundary.stop_detail.loglik_upper=limit.hi;return boundary;
  }
  const double center = y[n/2];
  // Range works even when the IQR vanishes in an admissible tied sample.
  const double unit = y.back()-y.front();
  if(!(unit>0)||!std::isfinite(unit)) {
    LstResult failed{NAN,NAN,df,NAN,0,LstStatus::NumericalFailure};
    failed.stop_detail.loglik_upper=INFINITY;
    const double m=y.front()/2+y.back()/2,s=y.back()/2-y.front()/2;
    const double point[2]={m,std::log(s)},ll=-LstCost{x,df,true}(point);
    if(std::isfinite(ll)&&std::isfinite(m)&&std::isfinite(s)&&s>0) {
      const double margin=256*std::numeric_limits<double>::epsilon()*n*(1+std::abs(ll));
      failed.stop_detail.candidates.push_back({{m,s,df},ll-margin,ll+margin,StopModel::Lst});
      failed.stop_detail.loglik_lower=ll-margin;
    }
    return failed;
  }
  if(df<1) {
    const auto proof=exponent>0?t_symmetry_detail::subunit(x,{y.data(),y.size()},df,maxit):t_symmetry_detail::Result{};
    if(proof.outcome==1){
      LstResult tied{NAN,NAN,df,NAN,proof.evaluations,LstStatus::NonUniqueSymmetry};
      tied.stop_detail=proof.detail;return tied;
    }
  }
  // Subunit likelihoods may have several modes. Search from data quantiles,
  // then require positive information and a contract-sized Newton correction.
  if(df<1) {
    std::vector<double> z=y;for(double& v:z)v=(v-center)/unit;
    LstCost cost{{z.data(),z.size()},df,true};BfgsControl ctl;ctl.maxit=maxit;ctl.grad_tol=std::max(tol,1e-7);
    LstResult best{NAN,NAN,df,-INFINITY,0,LstStatus::IterationFailure};best.certified=false;
    for(std::size_t j:{std::size_t(0),n/4,n/2,3*n/4,n-1})for(double scale:{.05,.25,1.}){
      const double start[2]={z[j],std::log(scale)};auto fit=bfgs_minimize(cost,start,ctl);
      if(fit.theta.size()!=2)continue;
      LstResult candidate{center+unit*fit.theta[0],unit*libm::exp(fit.theta[1]),df,-fit.f-n*std::log(unit),fit.iterations,LstStatus::Ok};candidate.certified=false;
      if(t_local_accuracy::refine(candidate,x,NAN,NAN,df,tol,maxit,false,candidate.df)&&candidate.logLik>best.logLik)best=candidate;
    }
    if(best.status==LstStatus::Ok){
      const auto proof=t_symmetry_detail::subunit(x,{y.data(),y.size()},df,maxit,best.mu,best.sigma);
      if(proof.outcome==1){LstResult tied{NAN,NAN,df,NAN,proof.evaluations,LstStatus::NonUniqueSymmetry};tied.stop_detail=proof.detail;return tied;}
    }
    if(exponent==0&&best.status!=LstStatus::Ok){
      best.status=LstStatus::NumericalFailure;
      t_shape_detail::retain_point(x,center,unit/2,df,false,best.stop_detail);
      best.stop_detail.loglik_upper=INFINITY;
    }
    return best;
  }
  for (double &v : y) v = (v-center)/unit;
  LstCost cost{{y.data(),y.size()},df,true};
  double mu = 0.0, scale = 0.5;
  for (int it = 0; it <= maxit; ++it) {
    const double p[2] = {mu,std::log(scale)};
    double g[2];
    cost.gradient(p,g);
    // EM supplies a nomination. Root inclusion establishes global
    // coverage, and the information correction checks public accuracy.
    const double score = std::hypot(scale*g[0],g[1]);
    if (std::isfinite(score) && score <= std::max(tol,1e-6)) {
      LstResult candidate{center+unit*mu,unit*scale,df,-cost(p)-n*std::log(unit),
                          it,LstStatus::Ok};
      candidate.certified=df>=1 &&
          t_location_detail::joint_inclusion(x,df,maxit,candidate.mu,candidate.sigma);
      candidate.singleton_proved=candidate.certified;
      if (!t_local_accuracy::refine(candidate,x,NAN,NAN,df,tol,maxit,false,candidate.df)) {
        candidate.status=LstStatus::NumericalFailure;
        candidate.accuracy_failure=true;
        record_accuracy(candidate,tol,{candidate.mu,candidate.sigma,candidate.df},
                        {std::max(std::abs(candidate.mu),candidate.sigma),candidate.sigma,0});
      }
      if (!candidate.certified || candidate.accuracy_failure) {
        t_shape_detail::retain_point(x,candidate.mu,candidate.sigma,df,false,candidate.stop_detail);
        candidate.stop_detail.loglik_upper=INFINITY;
      }
      return candidate;
    }
    if (it == maxit) break;
    double sw = 0.0, sx = 0.0;
    for (double v : y) {
      const double z = (v-mu)/scale;
      const double w = (1.0+1.0/df)/(1.0+z*z/df);
      sw += w; sx += w*v;
    }
    const double next = sx/sw;
    double ss = 0.0;
    for (double v : y) {
      const double z = (v-mu)/scale;
      ss += (1.0+1.0/df)/(1.0+z*z/df)*(v-next)*(v-next)/n;
    }
    mu = next; scale = std::sqrt(ss);
    if (!(scale > 0.0) || !std::isfinite(mu) || !std::isfinite(scale)) break;
  }
  LstResult failed{nan,nan,df,nan,maxit,LstStatus::IterationFailure};
  failed.stop_detail.loglik_upper=INFINITY;
  const double point[2]={center+unit*mu,std::log(unit*scale)},ll=-LstCost{x,df,true}(point);
  if(std::isfinite(ll)&&std::isfinite(point[0])&&std::isfinite(unit*scale)&&unit*scale>0) {
    const double margin=256*std::numeric_limits<double>::epsilon()*n*(1+std::abs(ll));
    failed.stop_detail.candidates.push_back({{point[0],unit*scale,df},ll-margin,ll+margin,StopModel::Lst});
    failed.stop_detail.loglik_lower=ll-margin;
  }
  return failed;
}

inline LstResult lst_mle_impl(span x, double tol, int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const std::size_t n = x.size();
  if (n < 3) return {nan,nan,nan,nan,0,LstStatus::NoProposal};
  std::vector<double> y;
  for (double v : x) {
    if (!std::isfinite(v)) return {nan,nan,nan,nan,0,LstStatus::InvalidStart};
    y.push_back(v);
  }
  std::sort(y.begin(), y.end());
  std::size_t run = 1;
  for (std::size_t i = 1; i < n; ++i) {
    run = y[i] == y[i-1] ? run + 1 : 1;
    if (2 * run >= n) return {nan,nan,nan,nan,0,LstStatus::NoProposal};
  }
  // Robust affine standardisation keeps the optimisation meaningful for
  // narrow clusters and heavy tails whose sample variance is enormous.
  const double center = y[n/2];
  const double unit = y[3*n/4] - y[n/4];
  if (!(unit > 0.0) || !std::isfinite(unit))
    return {nan,nan,nan,nan,0,LstStatus::InvalidStart};
  double mean = 0.0;
  for (double &v : y) { v = (v-center)/unit; mean += v / n; }
  double variance = 0.0;
  for (double v : y) variance += (v-mean)*(v-mean)/n;
  const double normal = -0.5*n*(std::log(2.0*cppunivariate::pi*variance)+1.0);
  BfgsControl ctl;
  // BFGS nominates a basin; the final observed-information correction
  // checks accuracy in public coefficient units.
  ctl.grad_tol = 1.220703e-4;
  ctl.maxit = maxit;
  BfgsResult best;
  best.f = INFINITY;
  double best_df = 1.0;
  BfgsResult cauchy;
  cauchy.f = INFINITY;
  // Profile grid, multiple nuisance starts, then joint refinement of each
  // grid candidate. Neither EM nor this joint search certifies uniqueness.
  for (double df : {1.0, 1.25, 1.5, 2.0, 3.0, 5.0, 10.0, 30.0, 100.0, 1000.0}) {
    LstCost fixed{{y.data(),y.size()},df};
    BfgsResult profile;
    profile.f = INFINITY;
    for (double mu : {mean, y[n/4], y[n/2], y[3*n/4]}) {
      double s = 1.0;
      for (int j = 0; j < maxit; ++j) {
        double sw = 0.0, sx = 0.0;
        for (double v : y) {
          const double z = (v-mu)/s;
          const double w = (df+1.0)/(df+z*z);
          sw += w; sx += w*v;
        }
        const double next = sx/sw;
        double ss = 0.0;
        for (double v : y) {
          const double z = (v-mu)/s;
          ss += (df+1.0)/(df+z*z)*(v-next)*(v-next)/n;
        }
        mu = next; s = std::sqrt(ss);
      }
      const double p[2] = {mu,std::log(s)};
      auto r = bfgs_minimize(fixed,p,ctl);
      consider_bfgs_candidate(profile,r);
    }
    if (df == 1.0) cauchy = profile;
    if (profile.theta.empty()) continue;
    if (df > 1.0) {
      LstCost joint{{y.data(),y.size()}};
      const double p[3] = {profile.theta[0],profile.theta[1],std::log(df-1.0)};
      auto r = bfgs_minimize(joint,p,ctl);
      if (consider_bfgs_candidate(best,r)) best_df = 1.0+libm::exp(r.theta[2]);
    }
  }
  const double tie = 1e-8*n;
  if (std::isfinite(cauchy.f) && cauchy.f <= best.f + tie) { best = cauchy; best_df = 1.0; }
  if (best.theta.empty()) return {nan,nan,nan,nan,0,LstStatus::BfgsFailure};
  // Prefer an attained finite member in numerical ties, except on the
  // asymptotic normal approach (df >= 1e5 has no resolved finite optimum).
  if((face_numerical_tie(normal,-best.f,tie) || face_numerical_tie(-best.f,normal,tie))) return {nan,nan,nan,nan,0,LstStatus::BfgsFailure};
  if (normal > -best.f + tie || (best_df >= 1e5 && normal >= -best.f-tie))
    return {center+unit*mean,unit*std::sqrt(variance),INFINITY,
            normal-n*std::log(unit),best.iterations,LstStatus::NormalBoundary};
  return {center+unit*best.theta[0],unit*libm::exp(best.theta[1]),best_df,
          -best.f-n*std::log(unit),best.iterations,
          best.status == BfgsStatus::Ok ? LstStatus::Ok : LstStatus::BfgsFailure};
}

namespace lst_detail {
// Refine every competitive grid-local maximum, retaining the endpoints.
// The grid nominates modes numerically; it is not an interval certificate.
struct Maximum {double point;bool converged;};
template <typename F>
inline Maximum maximize(F f,const std::vector<double>& grid,double tol,int maxit,
                        const std::vector<bool>& skip={}) {
  maxit = static_cast<int>(solver_budget(maxit));
  // A profile evaluation can itself perform a complete nuisance search.
  // Cache grid values without changing the nominated maxima or refinements.
  std::vector<double> values(grid.size());
  std::vector<bool> evaluated(grid.size(),false);
  auto at=[&](std::size_t j) {
    if(!evaluated[j]) {values[j]=f(grid[j]);evaluated[j]=true;}
    return values[j];
  };
  double best=grid.front(),value=at(0);bool converged=grid.size()==1&&std::isfinite(value);
  if(!std::isfinite(value))value=-INFINITY;
  for(std::size_t j=0;j<grid.size();++j) {
    if(!skip.empty() && skip[j])continue;
    const double v=at(j);
    // An unresolved conditional solve is not a peak to refine. In
    // particular, NaN must not poison later finite nominations or trigger
    // a complete refinement at every failed grid point.
    if(!std::isfinite(v))continue;
    if(v>value){value=v;best=grid[j];converged=false;}
    if((j&&v<at(j-1))||(j+1<grid.size()&&v<at(j+1)))continue;
    double lo=grid[j?j-1:0],hi=grid[j+1<grid.size()?j+1:j];
    double a=hi-(hi-lo)*.6180339887498948482,b=lo+(hi-lo)*.6180339887498948482;
    double fa=f(a),fb=f(b);
    for(int it=0;it<maxit&&hi-lo>tol;++it) {
      if(fa>fb){hi=b;b=a;fb=fa;a=hi-(hi-lo)*.6180339887498948482;fa=f(a);}
      else{lo=a;a=b;fa=fb;b=lo+(hi-lo)*.6180339887498948482;fb=f(b);}
    }
    if(best==grid[j]&&hi-lo<=tol)converged=true;
    if(std::max(fa,fb)>value){value=std::max(fa,fb);best=fa>fb?a:b;converged=hi-lo<=tol;}
  }
  return {best,converged};
}

// A fixed-shape, fixed-scale Student density decreases with |x-m|. Letting
// each observation choose its nearest m in a block bounds the log likelihood
// from above. Include the two outside neighbours so the bound covers every
// refinement bracket as well. Keep the original grid for all comparisons.
template<class Envelope>
inline std::vector<bool> location_exclusions(const std::vector<double>& grid,
    double n,double scale,double df,double mode,Envelope upper) {
  if(grid.size()<5)return {};
  const double ls=std::log(scale),radius=(grid.back()-grid.front())/libm::exp(ls);
  // Keep the full search when a squared residual could need the log fallback.
  if(!std::isfinite(radius*radius/df))return {};
  // Allow for sequential sums and cancellation between the common log
  // normalizer and the nonnegative tail penalties in both evaluations.
  const double margin=256*std::numeric_limits<double>::epsilon()*n;
  const double base=1+n*(std::abs(ls)+std::abs(mode));
  std::vector<bool> skip(grid.size(),false);
  struct Block {std::size_t first,last;};
  std::vector<Block> pending{{0,grid.size()-1}};
  double best=-INFINITY;
  while(!pending.empty()) {
    const auto block=pending.back();pending.pop_back();
    const auto a=block.first,b=block.last;
    if(std::isfinite(best)) {
      const double bound=upper(grid[a?a-1:a],grid[std::min(b+1,grid.size()-1)]);
      if(std::isfinite(bound) && bound+margin*(base+std::abs(bound)+std::abs(best))<best) {
        std::fill(skip.begin()+a,skip.begin()+b+1,true);
        continue;
      }
    }
    if(b-a<4)continue;
    const auto j=a+(b-a)/2;
    const double value=upper(grid[j],grid[j]);
    if(std::isfinite(value))best=std::max(best,value);
    pending.push_back({j+1,b});pending.push_back({a,j});
  }
  return skip;
}
inline LstResult conditional(span x,double df,double mu,double sigma,double tol,int maxit,bool certify_location=false) {
  maxit = static_cast<int>(solver_budget(maxit));
  const double nan=std::numeric_limits<double>::quiet_NaN();
  LstResult bad{nan,nan,df,nan,0,LstStatus::InvalidStart};
  bad.stop_detail.loglik_upper=INFINITY;
  if(x.empty()||!(tol>0)||maxit<1||!std::isfinite(df)||!(df>0))return bad;
  std::vector<double> y(x.begin(),x.end());for(double v:y)if(!std::isfinite(v))return bad;std::sort(y.begin(),y.end());
  // Shape is fixed throughout this nuisance search; preserve LstCost's
  // per-observation grouping and input-order reduction exactly.
  const double c=special::log_t_mode(df);
  auto log_distance=[](double v,double m){
    const double d=std::abs(v-m);
    return std::isfinite(d)?std::log(d):special::log_sum_exp(std::log(std::abs(v)),std::log(std::abs(m)));
  };
  auto envelope=[&](double lo,double hi,double s) -> double {
    const double ls=std::log(s);
    // LstCost reconstructs s from log(s); keep that rounding.
    const double represented=libm::exp(ls);
    if(!(represented>0) || !std::isfinite(represented))return -INFINITY;
    double f=0;
    for(double v:x) {
      const double m=lo<hi?std::clamp(v,lo,hi):lo;
      const double z=(v-m)/represented,q=z*z/df;
      double tail;
      if(std::isfinite(q))tail=std::log1p(q);
      else {
        const double w=2*(log_distance(v,m)-ls)-std::log(df);
        tail=std::max(w,0.0)+std::log1p(libm::exp(-std::abs(w)));
      }
      f+=ls-c+0.5*(df+1.0)*tail;
    }
    return -f;
  };
  auto ll=[&](double m,double s){return envelope(m,m,s);};
  const auto retain=[&](double m,double s){
    const double value=ll(m,s);
    if(std::isfinite(m)&&std::isfinite(s)&&s>0&&std::isfinite(value)) {
      const double margin=256*std::numeric_limits<double>::epsilon()*y.size()*(1+std::abs(value));
      bad.stop_detail.candidates.push_back({{m,s,df},value-margin,value+margin,StopModel::Lst});
      bad.stop_detail.loglik_lower=value-margin;
    }
  };
  double m=mu,s=sigma;
  if(std::isnan(s)) {
    std::size_t k=0;double log_r=-INFINITY;for(double v:y){k+=v==m;log_r=std::max(log_r,log_distance(v,m));}
    const double exponent=libm::fma(df,static_cast<double>(y.size()-k),-static_cast<double>(k));
    if(exponent<0){bad.status=LstStatus::Unbounded;bad.stop_detail.loglik_lower=INFINITY;bad.stop_detail.loglik_upper=INFINITY;return bad;}
    // At equality every nonzero residual contributes a strict factor below
    // its collapse limit, so the supremum is never attained at held mu.
    if(exponent==0){
      const double shape_term=.5*(df+1)*(y.size()-k)*std::log(df);
      double limit=y.size()*c+shape_term,magnitude=std::abs(y.size()*c)+std::abs(shape_term);
      for(double v:y)if(v!=m){const double term=(df+1)*log_distance(v,m);limit-=term;magnitude+=std::abs(term);}
      const double margin=256*std::numeric_limits<double>::epsilon()*(1+y.size())*(1+magnitude);
      bad.status=LstStatus::ScaleBoundary;bad.stop_detail.limit_coef={m,df};
      bad.stop_detail.limit_model=StopModel::TCollapsePath;
      bad.stop_detail.limit_loglik=limit;bad.stop_detail.loglik_lower=limit-margin;
      bad.stop_detail.loglik_upper=limit+margin;return bad;
    }
    // The total log-scale score decreases strictly; expand before bisecting.
    // Log weights also retain products of huge df and tiny tail probabilities.
    const double lower=std::log(std::numeric_limits<double>::denorm_min()),upper=std::log(std::numeric_limits<double>::max());
    auto score=[&](double t){double g=-static_cast<double>(y.size());for(double v:y){const double z=2*(log_distance(v,m)-t)-std::log(df);g+=libm::exp(std::log1p(df)-std::max(-z,0.0)-std::log1p(libm::exp(-std::abs(z))));}return g;};
    double lo=std::max(lower,log_r-350),hi=std::min(upper,log_r+2),step=32;
    for(std::int64_t bracket_pass=0; bracket_pass<solver_budget(maxit) && (score(lo)<=0 && lo>lower); ++bracket_pass){lo=std::max(lower,lo-step);step*=2;}
    step=32;for(std::int64_t bracket_pass=0; bracket_pass<solver_budget(maxit) && (score(hi)>=0 && hi<upper); ++bracket_pass){hi=std::min(upper,hi+step);step*=2;}
    if(!(score(lo)>0 && score(hi)<0)){bad.status=LstStatus::IterationFailure;retain(m,libm::exp(lo/2+hi/2));return bad;}
    for(int it=0;it<maxit && hi-lo>1e-12;++it){const double t=lo/2+hi/2;if(score(t)>0)lo=t;else hi=t;}
    const double midpoint=lo/2+hi/2;
    // A practical roundoff margin for log weights and sequential reduction.
    // A positive/negative pair brackets the exact monotone root, conditional
    // on these computed comparisons; a small score alone is insufficient.
    double magnitude=4+std::log1p(df)+y.size();
    for(double v:y)if(v!=m)magnitude=std::max(magnitude,std::abs(2*(log_distance(v,m)-midpoint)-std::log(df)));
    const double margin=256*std::numeric_limits<double>::epsilon()*y.size()*magnitude;
    const double left=std::max(lower,midpoint-5e-9),right=std::min(upper,midpoint+5e-9);
    if(certify_location && !(score(left)>margin&&score(right)<-margin)){
      bad.status=LstStatus::NumericalFailure;
      const double candidate=libm::exp(midpoint),value=ll(m,candidate);
      if(std::isfinite(value)) {
        const double allowance=256*std::numeric_limits<double>::epsilon()*y.size()*(1+std::abs(value));
        bad.stop_detail.candidates.push_back({{m,candidate,df},value-allowance,value+allowance,StopModel::Lst});
        bad.stop_detail.loglik_lower=value-allowance;bad.stop_detail.loglik_upper=INFINITY;
      }
      return bad;
    }
    s=libm::exp(midpoint);
    if(s>0 && std::isfinite(s) && std::abs(std::log(s)-midpoint)>5e-9){bad.status=LstStatus::NumericalFailure;retain(m,s);return bad;}
    if(!(hi-lo<=1e-10 && s>0 && std::isfinite(s) && std::abs(score(std::log(s)))<1e-3)){bad.status=LstStatus::IterationFailure;retain(m,s);return bad;}

  } else if(std::isnan(m) && certify_location) {
    const auto certificate=t_location_detail::solve(x,s,df,maxit);
    if(certificate.failure){
      bad.status=certificate.failure==1?LstStatus::CertificateBudget:
        certificate.failure==2?LstStatus::CertificateTie:LstStatus::NumericalFailure;
      bad.iterations=certificate.evaluations;bad.stop_detail=certificate.detail;return bad;
    }
    m=certificate.location;
  } else if(std::isnan(m)) {
    std::vector<double> grid=y;
    for(std::size_t j=1;j<y.size();++j)for(int k=1;k<8;++k)grid.push_back(y[j-1]+(y[j]-y[j-1])*k/8);
    for(double v:y)for(double d:{-.5,.5})if(v+d*s>y.front()&&v+d*s<y.back())grid.push_back(v+d*s);
    std::sort(grid.begin(),grid.end());grid.erase(std::unique(grid.begin(),grid.end()),grid.end());
    const auto skip=location_exclusions(grid,x.size(),s,df,c,
      [&](double a,double b){return envelope(a,b,s);});
    const auto optimum=maximize([&](double a){return ll(a,s);},grid,1e-10*s,maxit,skip);
    if(!optimum.converged){bad.status=LstStatus::IterationFailure;return bad;}
    m=optimum.point;
  }
  const double value=ll(m,s);
  if(!std::isfinite(value)){bad.status=LstStatus::NumericalFailure;return bad;}
  LstResult out{m,s,df,value,0,LstStatus::Ok};
  out.singleton_proved=certify_location;
  return out;
}
}
inline LstResult lst_mle_impl(span x,double tol,int maxit,double mu,double sigma,double df) {
  maxit = static_cast<int>(solver_budget(maxit));
  if(std::isnan(mu)&&std::isnan(sigma))return std::isnan(df)?lst_mle_impl(x,tol,maxit):lst_mle_fixed_df(x,df,tol,maxit);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  if(!std::isnan(df)) {
    if(!std::isfinite(df)||df<=0)return {nan,nan,df,nan,0,LstStatus::InvalidDf};
    return lst_detail::conditional(x,df,mu,sigma,tol,maxit,true);
 }
  if(x.empty())return {nan,nan,nan,nan,0,LstStatus::InvalidStart};
  // With free scale and held location the lowest df has the weakest
  // collapse exponent; the equality supremum is the df=1 collapse face.
  const double floor=std::isnan(mu) ? 1.0 : 0.0;
  if(std::isnan(sigma)) {
    std::size_t k=0;for(double v:x)k+=v==mu;
    if((floor==0 && k>0) || 2*k>x.size())return {mu,nan,1,INFINITY,0,LstStatus::Unbounded};
  }
  auto profile=[&](double t){return lst_detail::conditional(x,floor+libm::exp(t),mu,sigma,tol,maxit);};
  std::vector<double> grid;for(double t=-12;t<=16;t+=.5)grid.push_back(t);
  StopDetail nomination;nomination.loglik_upper=INFINITY;
  const auto optimum=lst_detail::maximize([&](double a){
    const auto point=profile(a);t_shape_detail::retain_candidates(point.stop_detail,nomination);
    if(nomination.candidates.empty())t_shape_detail::retain_point(x,
      std::isfinite(point.mu)?point.mu:(std::isnan(mu)?x[0]:mu),
      std::isfinite(point.sigma)&&point.sigma>0?point.sigma:(std::isnan(sigma)?1.:sigma),
      floor+libm::exp(a),false,nomination);
    return point.logLik;
  },grid,1e-8,maxit);
  if(!optimum.converged){
    LstResult failed{nan,nan,nan,nan,maxit,LstStatus::IterationFailure};failed.stop_detail=nomination;return failed;
  }
  auto best=profile(optimum.point);const auto edge=lst_detail::conditional(x,1,mu,sigma,tol,maxit);
  // A pointwise face comparison cannot select a global limit model.
  const double tie=1e-8*x.size();
  if(floor==1&&edge.status==LstStatus::Ok&&edge.logLik>=best.logLik-tie){
    StopDetail point,face;
    t_shape_detail::retain_point(x,best.mu,best.sigma,best.df,false,point);
    t_shape_detail::retain_point(x,edge.mu,edge.sigma,1,false,face);
    if(point.candidates.empty()||face.candidates.empty()||!(point.loglik_lower>face.candidates.front().loglik_upper))best=edge;
  }
  if(best.status==LstStatus::Ok) {
    StopDetail point;t_shape_detail::retain_point(x,best.mu,best.sigma,best.df,false,point);
    const auto normal=norm_mle(x,mu,sigma);
    const auto face=t_shape_detail::normal_point(x,normal.mean,normal.sd);
    const bool disproved=!point.candidates.empty()&&!face.candidates.empty()&&
      point.loglik_lower>face.candidates.front().loglik_upper;
    // An unresolved certificate preserves the legacy face classification.
    if(!disproved&&(normal.logLik>best.logLik+tie||(best.df>1e5&&normal.logLik>=best.logLik-tie))) {
      LstResult result{normal.mean,normal.sd,INFINITY,normal.logLik,0,LstStatus::NormalBoundary};
      result.certified=false;result.stop_detail=face;
      result.stop_detail.candidates.insert(result.stop_detail.candidates.begin(),point.candidates.begin(),point.candidates.end());
      result.stop_detail.limit_model=StopModel::Norm;result.stop_detail.limit_coef={normal.mean,normal.sd};
      result.stop_detail.limit_loglik=normal.logLik;result.stop_detail.loglik_upper=INFINITY;
      return result;
    }
    if(t_shape_detail::dominated(point,face)){
      best.status=LstStatus::NumericalFailure;best.stop_detail=point;return best;
    }
  }
  best.certified=false;
  return best;
}

inline LstResult lst_mle_certified(span x,double tol,int maxit,std::int64_t budget=-1,bool allow_fallback=false) {
  maxit = static_cast<int>(solver_budget(maxit));
  if(!(tol>0)||!std::isfinite(tol))return {NAN,NAN,NAN,NAN,0,LstStatus::InvalidStart};
  if(budget<0)budget=certificate_budget(maxit);
  // Keep the global enclosure at basin resolution. The representative's
  // coefficient accuracy is established by the information correction below.
  const auto c=t_certificate(x,1,budget,maxit,1e-6);
  t_wide_detail::Endpoint endpoint;
  if (c.status == TCertificateStatus::NumericalFailure && c.profiles < budget) {
    const int steps = static_cast<int>(std::min<std::int64_t>(maxit, budget-c.profiles));
    endpoint = t_wide_detail::solve(x,tol,steps);
    if (endpoint.excludes_larger) {
      LstResult fit{endpoint.mu,endpoint.scale,1,endpoint.loglik.mid(),
                    c.profiles+endpoint.iterations,LstStatus::Ok};
      fit.restricted = 16u;
      fit.singleton_proved = true;
      return fit;
    }
  }
  LstStatus status=LstStatus::NumericalFailure;
  switch(c.status){
    case TCertificateStatus::Finite:case TCertificateStatus::Cauchy:status=LstStatus::Ok;break;
    case TCertificateStatus::Normal:status=LstStatus::NormalBoundary;break;
    case TCertificateStatus::Collapse:status=LstStatus::ScaleBoundary;break;
    case TCertificateStatus::Unbounded:status=LstStatus::Unbounded;break;
    case TCertificateStatus::Budget:status=LstStatus::CertificateBudget;break;
    case TCertificateStatus::Tie:status=LstStatus::CertificateTie;break;
    case TCertificateStatus::InvalidData:status=LstStatus::InvalidStart;break;
    default:break;
  }
  LstResult r{c.mu,c.scale,c.nu,c.logLik,c.profiles,status};r.stop_detail=c.stop_detail;r.singleton_proved=status==LstStatus::Ok;
  if(status==LstStatus::Ok&&r.df==1)r.restricted=16u;
  // The global enclosure identifies the maximizer's basin. Refine its
  // representative with a positive-definite observed-information correction.
  if (r.status==LstStatus::Ok &&
      !t_local_accuracy::refine(r,x,NAN,NAN,NAN,tol,maxit,false,r.df)) {
    r.status=LstStatus::NumericalFailure;
    r.accuracy_failure=true;
    record_accuracy(r,tol,{r.mu,r.sigma,r.df},{std::max(std::abs(r.mu),r.sigma),r.sigma,r.df});
  }
  if(allow_fallback && (r.status==LstStatus::NumericalFailure ||
     r.status==LstStatus::CertificateTie ||
     (r.status==LstStatus::CertificateBudget && maxit>=200)) &&
     t_local_accuracy::joint_fallback(r,x,tol,maxit,false,r.df)) {
    r.status=LstStatus::Ok;
    if(r.df==kLstDfLower)r.restricted|=16u;
  }
  if (endpoint.loglik.valid() && r.status == LstStatus::NumericalFailure) {
    // The disk certifies a conditional maximum only. Keep it as a witness.
    r.status = LstStatus::ShapeUnresolved;
    r.certified = false;
    r.iterations += endpoint.iterations;
    auto& detail = r.stop_detail;
    detail.candidates.push_back({{endpoint.mu,endpoint.scale,1},
        endpoint.loglik.lo,endpoint.loglik.hi,StopModel::Lst});
    detail.loglik_lower = std::fmax(detail.loglik_lower,endpoint.loglik.lo);
    detail.loglik_upper = INFINITY;
  }
  return r;
}
inline LstResult lst_mle(span x,double tol=1e-10,int maxit=200) {
  auto result = [&]() -> LstResult {
  maxit = static_cast<int>(solver_budget(maxit));
  auto r=lst_mle_certified(x,tol,maxit,-1,true);
  if(r.status==LstStatus::Ok && r.df==kLstDfLower) r.restricted|=16u;
  return r;

  }();
  if(result.status==LstStatus::NormalBoundary)result.stop_detail.limit_model=StopModel::Norm;
  auto& detail=result.stop_detail;
  auto& coef=detail.limit_coef;
  if(coef.size()==2 && std::isfinite(detail.limit_loglik)) {
    if(detail.limit_model==StopModel::Unif && !x.empty()) {
      // Endpoints are public coordinates; round outwards to retain sample support.
      coef[0]=std::min(coef[0],*std::min_element(x.begin(),x.end()));
      coef[1]=std::max(coef[1],*std::max_element(x.begin(),x.end()));
    }
    double sum=0,carry=0;bool evaluated=true;
    for(double v:x) {
      double term=0;
      switch(detail.limit_model) {
        case StopModel::Norm:term=distributions::dnorm(v,coef[0],coef[1],true);break;
        case StopModel::Unif:term=distributions::dunif(v,coef[0],coef[1],true);break;
        case StopModel::Hnorm:term=distributions::dhnorm(v,coef[0],coef[1],true);break;
        case StopModel::Lnorm:term=distributions::dlnorm(v,coef[0],coef[1],true);break;
        case StopModel::Pareto:term=distributions::dpareto(v,coef[0],coef[1],true);break;
        default:evaluated=false;break;
      }
      term-=carry;const double next=sum+term;carry=(next-sum)-term;sum=next;
    }
    if(evaluated && detail.limit_model==StopModel::Norm && std::isfinite(sum)) {
      for(auto& candidate:detail.candidates) {
        if(candidate.model!=detail.limit_model || candidate.coef!=coef)continue;
        const double roundoff=16*std::numeric_limits<double>::epsilon()*(x.size()+std::abs(sum));
        if(sum<candidate.loglik_lower-roundoff || sum>candidate.loglik_upper+roundoff)
          candidate.loglik_lower=candidate.loglik_upper=sum;
      }
    }
    if(evaluated) {detail.limit_loglik=sum;if(result.status==LstStatus::NormalBoundary)result.logLik=sum;
      if(!std::isfinite(sum))result.status=LstStatus::NumericalFailure;}
  }
  return result;
}
inline LstResult lst_mle_held(span x,double tol,int maxit,double mu,double sigma,double df) {
  maxit = static_cast<int>(solver_budget(maxit));
  StopDetail face_witness;double normal_coefficient=NAN;
  std::int64_t joint_budget=0;
  const auto checked=[&](LstResult result){
    const bool normal=result.status==LstStatus::NormalBoundary;
    if(!normal&&result.status!=LstStatus::Ok)return result;
    if(face_witness.candidates.empty()&&!(normal&&normal_coefficient>0))return result;
    StopDetail point;
    if(normal)point=t_shape_detail::normal_point(x,result.mu,result.sigma);
    else t_shape_detail::retain_point(x,result.mu,result.sigma,result.df,false,point);
    const bool wrong=t_shape_detail::dominated(point,face_witness)||(normal&&normal_coefficient>0);
    if(wrong){result.status=LstStatus::NumericalFailure;result.certified=false;result.stop_detail=point;}
    return result;
  };
  if(std::isnan(mu)&&std::isnan(sigma)&&std::isnan(df))return lst_mle(x,tol,maxit);
  if(std::isnan(df)) {
    if(x.empty()||!(tol>0)||!std::isfinite(tol)||maxit<1 ||
       (!std::isnan(mu)&&!std::isfinite(mu)) ||
       (!std::isnan(sigma)&&(!(sigma>0)||!std::isfinite(sigma))))
      return {NAN,NAN,NAN,NAN,0,LstStatus::InvalidStart};
    for(double v:x)if(!std::isfinite(v))return {NAN,NAN,NAN,NAN,0,LstStatus::InvalidStart};
    if(std::isnan(sigma)&&std::count(x.begin(),x.end(),mu)>0) {
      LstResult unbounded{mu,NAN,NAN,INFINITY,0,LstStatus::Unbounded};
      unbounded.stop_detail.loglik_lower=INFINITY;unbounded.stop_detail.loglik_upper=INFINITY;return unbounded;
    }
    if(!std::isnan(mu)&&!std::isnan(sigma)) {
      const auto c=t_shape_detail::solve(x,mu,sigma,false,maxit,tol);
      const auto status=c.status==0?LstStatus::Ok:c.status==1?LstStatus::NormalBoundary:
        c.status==2?LstStatus::CertificateBudget:c.status==3?LstStatus::CertificateTie:LstStatus::NumericalFailure;
      LstResult result{mu,sigma,c.shape,c.loglik,c.evaluations,status};result.stop_detail=c.detail;
      if(c.status==0||c.status==1||tol<std::numeric_limits<double>::epsilon())return result;
      auto legacy=lst_mle_impl(x,tol,maxit,mu,sigma,df);
      if(legacy.status==LstStatus::Ok||legacy.status==LstStatus::NormalBoundary){
        StopDetail point;
        if(legacy.status==LstStatus::Ok)t_shape_detail::retain_point(x,legacy.mu,legacy.sigma,legacy.df,false,point);
        else point=t_shape_detail::normal_point(x,legacy.mu,legacy.sigma);
        if(t_shape_detail::dominated(point,c.detail)){
          legacy.status=LstStatus::NumericalFailure;legacy.stop_detail=point;return legacy;
        }
        legacy.certified=false;return legacy;
      }
      return result;
    }
    const auto normal_proof=t_signed_detail::solve(x,mu,sigma,false,maxit);
    face_witness=normal_proof.detail;normal_coefficient=normal_proof.coefficient_lower;
    joint_budget=certificate_budget(maxit)-normal_proof.evaluations;
    if(normal_proof.proved){
      const auto& c=normal_proof.detail.limit_coef;
      LstResult result{c[0],c[1],INFINITY,normal_proof.detail.limit_loglik,normal_proof.evaluations,LstStatus::NormalBoundary};
      result.stop_detail=normal_proof.detail;return result;
    }
    if(std::isfinite(mu) && std::isnan(sigma) && normal_coefficient>0) {
      std::vector<double> sorted(x.begin(),x.end());std::sort(sorted.begin(),sorted.end());
      const auto largest=collapse_multiplicity(x);
      if(largest<x.size()-largest && t_symmetry_detail::symmetric({sorted.data(),sorted.size()},mu)) {
        const auto budget=joint_budget;
        joint_budget=0;
        auto joint=lst_mle_certified(x,tol,maxit,budget);
        if(joint.status==LstStatus::Ok && joint.certified && joint.df>1) {
          joint.mu=mu;
          StopDetail witness;
          t_shape_detail::retain_point(x,mu,joint.sigma,joint.df,false,witness);
          const auto excluded=t_signed_detail::exclude_subunit(x,mu,witness.loglik_lower,
            maxit,std::max<std::int64_t>(0,budget-joint.iterations));
          if(excluded.proved && t_local_accuracy::refine(joint,x,mu,NAN,NAN,tol,maxit,false,joint.df)) {
            joint.iterations+=normal_proof.evaluations+excluded.evaluations;
            return joint;
          }
        }
      }
    }
    if(std::isnan(mu)&&!std::isnan(sigma)) {
      const auto shape=t_location_detail::decreasing_shape(x,sigma,maxit);
      joint_budget-=shape.evaluations;
      if(shape.result==1) {
        const auto location=t_location_detail::solve(x,sigma,1,maxit,certificate_budget(maxit)-shape.evaluations);
        LstResult certified{location.location,sigma,1,NAN,shape.evaluations+location.evaluations,LstStatus::NumericalFailure};
        certified.stop_detail=location.detail;
        if(location.failure==1)certified.status=LstStatus::CertificateBudget;
        else if(location.failure==2)certified.status=LstStatus::CertificateTie;
        else if(location.failure==0) {
          const auto value=lst_detail::conditional(x,1,location.location,sigma,tol,maxit);
          if(value.status==LstStatus::Ok){certified.status=LstStatus::Ok;certified.logLik=value.logLik;certified.restricted=16u;certified.singleton_proved=true;}
        }
        if(certified.status==LstStatus::NumericalFailure||certified.status==LstStatus::CertificateBudget) {
          const auto numerical=lst_mle_impl(x,tol,maxit,mu,sigma,df);
          if(numerical.status==LstStatus::Ok||numerical.status==LstStatus::NormalBoundary)return checked(numerical);
        }
        return certified;
      }
      if(shape.result==2) {
        const auto numerical=lst_mle_impl(x,tol,maxit,mu,sigma,df);
        if(numerical.status==LstStatus::Ok||numerical.status==LstStatus::NormalBoundary)return checked(numerical);
        const auto witness=lst_detail::conditional(x,1,x[0],sigma,tol,maxit);
        LstResult stopped{NAN,NAN,NAN,NAN,shape.evaluations,LstStatus::CertificateBudget};
        stopped.stop_detail.budget_exhausted=true;
        if(std::isfinite(witness.logLik)) {
          const double margin=256*std::numeric_limits<double>::epsilon()*x.size()*(1+std::abs(witness.logLik));
          stopped.stop_detail.candidates.push_back({{x[0],sigma,1},witness.logLik-margin,witness.logLik+margin,StopModel::Lst});
          stopped.stop_detail.loglik_lower=witness.logLik-margin;stopped.stop_detail.loglik_upper=INFINITY;
        }
        return stopped;
      }
    }
    // Remaining two-dimensional constrained profiles keep converged
    // numerical fits explicitly marked uncertified.
  }
  auto r=checked(lst_mle_impl(x,tol,maxit,mu,sigma,df));
  if(std::isnan(df) && r.status==LstStatus::Ok) {
    r.certified=false;
    const bool held_location=std::isfinite(mu)&&std::isnan(sigma)&&normal_coefficient>0;
    const bool held_scale=std::isnan(mu)&&std::isfinite(sigma)&&r.df>1;
    if(joint_budget>0 && (held_location || held_scale)) {
      auto verified=r;
      if(t_local_accuracy::refine(verified,x,mu,sigma,df,tol,maxit,false,verified.df)) {
        const int work=held_location?
          t_cert_detail::held_profile::certify_location(x,mu,verified.sigma,verified.df,
            false,tol,maxit,joint_budget):
          t_cert_detail::held_profile::certify(x,verified.mu,sigma,verified.df,
            false,tol,maxit,joint_budget);
        if(work>0){verified.certified=true;verified.iterations+=work;return verified;}
      }
    }
  }
  if(r.status==LstStatus::Ok && (std::isnan(df) && std::isnan(mu)) && r.df==kLstDfLower) r.restricted|=16u;
  return r;
}
inline LstResult lst_mle(span x,double tol,int maxit,double mu,double sigma,double df) {
  auto result = [&]() -> LstResult {
 auto r=lst_mle_held(x,tol,maxit,mu,sigma,df);
 if(r.status==LstStatus::Ok&&!r.certified && !t_local_accuracy::refine(r,x,mu,sigma,df,tol,maxit,false,r.df)){r.status=LstStatus::NumericalFailure;r.accuracy_failure=true;{if(r.sigma>0 && r.df>0)record_accuracy(r,tol,{r.mu,r.sigma,r.df},{std::isnan(mu)?std::max(std::abs(r.mu),r.sigma):0,std::isnan(sigma)?r.sigma:0,std::isnan(df)?r.df:0});else{r.stop_detail.accuracy_stop=AccuracyStop::None;r.stop_detail.attainable_tol=NAN;}}}
 if(r.status==LstStatus::Ok&&!r.certified&&std::isnan(df)&&std::isnan(mu)){
  if(r.df==1)r.restricted|=16u;else r.restricted&=~16u;
 }
 return r;

  }();
  if(result.status==LstStatus::NormalBoundary)result.stop_detail.limit_model=StopModel::Norm;
  auto& detail=result.stop_detail;
  auto& coef=detail.limit_coef;
  if(coef.size()==2 && std::isfinite(detail.limit_loglik)) {
    if(detail.limit_model==StopModel::Unif && !x.empty()) {
      // Endpoints are public coordinates; round outwards to retain sample support.
      coef[0]=std::min(coef[0],*std::min_element(x.begin(),x.end()));
      coef[1]=std::max(coef[1],*std::max_element(x.begin(),x.end()));
    }
    double sum=0,carry=0;bool evaluated=true;
    for(double v:x) {
      double term=0;
      switch(detail.limit_model) {
        case StopModel::Norm:term=distributions::dnorm(v,coef[0],coef[1],true);break;
        case StopModel::Unif:term=distributions::dunif(v,coef[0],coef[1],true);break;
        case StopModel::Hnorm:term=distributions::dhnorm(v,coef[0],coef[1],true);break;
        case StopModel::Lnorm:term=distributions::dlnorm(v,coef[0],coef[1],true);break;
        case StopModel::Pareto:term=distributions::dpareto(v,coef[0],coef[1],true);break;
        default:evaluated=false;break;
      }
      term-=carry;const double next=sum+term;carry=(next-sum)-term;sum=next;
    }
    if(evaluated && detail.limit_model==StopModel::Norm && std::isfinite(sum)) {
      for(auto& candidate:detail.candidates) {
        if(candidate.model!=detail.limit_model || candidate.coef!=coef)continue;
        const double roundoff=16*std::numeric_limits<double>::epsilon()*(x.size()+std::abs(sum));
        if(sum<candidate.loglik_lower-roundoff || sum>candidate.loglik_upper+roundoff)
          candidate.loglik_lower=candidate.loglik_upper=sum;
      }
    }
    if(evaluated) {detail.limit_loglik=sum;if(result.status==LstStatus::NormalBoundary)result.logLik=sum;
      if(!std::isfinite(sum))result.status=LstStatus::NumericalFailure;}
  }
  return result;
}

inline bool family_point(const LstResult&, const FitCandidate& c) {
  return (c.model == StopModel::None || c.model == StopModel::Lst) && c.coef.size() == 3 &&
         std::isfinite(c.coef[0]) && std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]) &&
         c.coef[1] > 0 && c.coef[2] > 0;
}
// Certificate ties list witnesses with likelihood bounds; the symmetry proof's
// candidates are likelihood witnesses, not accurate maximizers (README).
inline bool accurate_point(const LstResult&, const FitCandidate&) { return false; }

inline FitOutcome outcome(const LstResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.accuracy_failure) return FitOutcome::failure(OutcomeReason::NoConvergence);
  switch (r.status) {
    case LstStatus::Ok: return r.singleton_proved ? FitOutcome::singleton(r.certified) : FitOutcome::unknown_cardinality(r.certified);
    case LstStatus::BfgsFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case LstStatus::InvalidStart: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case LstStatus::NoProposal: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case LstStatus::NormalBoundary: return FitOutcome::limit(r.certified);
    case LstStatus::InvalidDf: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case LstStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case LstStatus::ScaleBoundary: return FitOutcome::nonexistence(OutcomeReason::Unattained);
    case LstStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case LstStatus::CertificateBudget: return FitOutcome::budget();
    case LstStatus::CertificateTie: return comparison_outcome_of(r, StopModel::Lst);
    case LstStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
    case LstStatus::ShapeUnresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case LstStatus::NonUniqueSymmetry: return equal_faces_outcome(r.stop_detail, r.certified, StopModel::Lst);
  }
  return {};
}


} // namespace cppunivariate
