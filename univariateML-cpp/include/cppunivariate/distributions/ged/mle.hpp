// Generalized Error Distribution (GED, symmetric) MLE on (mu, sigma, nu).
//
// Fitting reparam phi = (mu, log sigma, log(nu - 1)). Pure-libm log-density via
// log_dged_unit, so the standalone fit doesn't need Rmath.
//
// Density at (mu, sigma, nu): f(x) = (1/sigma) * f_unit((x-mu)/sigma; nu)
// where f_unit is the standardised GED used by dged().

#pragma once
#include "../../core/libm.hpp"
#include "../../core/maximizer_set.hpp"
#include "../norm/dpqr.hpp"
#include "../unif/dpqr.hpp"
#include "../hnorm/dpqr.hpp"
#include "../lnorm/dpqr.hpp"
#include "../pareto/dpqr.hpp"
#include "../../core/outcome.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/face_compare.hpp"
#include "../../core/precision.hpp"
#include "../../core/multistart.hpp"

#include "../../core/bfgs.hpp"
#include "../../core/finite_diff.hpp"
#include "../../core/reductions.hpp"
#include "../../core/reparam.hpp"
#include "../../core/span.hpp"
#include "../norm/mle.hpp"
#include "../../special/skewed_densities.hpp"
#include "../../special/special.hpp"

#include <algorithm>
#include <vector>
#include <cmath>
#include <cstddef>
#include <limits>

namespace cppunivariate {
inline constexpr double kGedNuLower = 1.0;


enum class GedStatus { Ok = 0, BfgsFailure, InvalidStart, UniformBoundary, InvalidShape, Nonunique, UniformUnresolved, TransformFailure, Unbounded };

struct GedResult {
  double mu;
  double sigma;
  double nu;
  double logLik;
  int iterations;
  GedStatus status; unsigned restricted = 0;
 StopDetail stop_detail{};
  // True only after the conditional/global certificate accepts the result.
  bool certified = false;
  // Internal distinction between an exact tie and overlapping numerical bounds.
  bool proved_tie = false;
  bool search_failed = false;
  double comparison_logLik=NAN;
  MaximizerSet maximizers{}; bool singleton_proved = false;
};

#include "free_shape_bounds.hpp"

// Per-obs nll in phi-space (with a = x - mu, w = |a|/(sigma * lambda),
// W = 0.5 * w^nu, K = log 2 - psi(1/nu)/2 + 3 psi(3/nu)/2,
// u = nu * log w - K):
//   nll_per = phi[1] + W + C(nu),  C(nu) = -log nu + 1.5 lgamma(1/nu)
//                                          - 0.5 lgamma(3/nu) + log 2.
// Per-observation Hessian (sympy-derived; verified vs numerical diff):
//   H_per[0][0] = nu (nu - 1) W / a^2
//   H_per[0][1] = nu^2 W / a
//   H_per[0][2] = -nu W (u + 1) / a
//   H_per[1][1] = nu^2 W
//   H_per[1][2] = -nu W (u + 1)
//   H_per[2][2] = d^2 C / d ln^2 + W (u^2 + u)
//                 - (W / (2 nu)) (trigamma(1/nu) - 9 trigamma(3/nu))
// where d^2 C / d ln^2 = (3/(2 nu)) (psi(1/nu) - psi(3/nu))
//                       + (3/(2 nu^2)) (trigamma(1/nu) - 3 trigamma(3/nu)).
struct GedCost {
  span x;
  int dim() const { return 3; }
  double operator()(const double *phi) const {
    const double mu = phi[0];
    const double sigma = cppunivariate::from_log(phi[1]);
    const double nu = cppunivariate::from_log(phi[2]);
    if (!std::isfinite(sigma) || !std::isfinite(nu) || sigma <= 0.0 ||
        nu <= 0.0) {
      return std::numeric_limits<double>::infinity();
    }
    const double log_sigma = std::log(sigma);
    double neg = 0.0;
    for (auto v : x) {
      const double z = (v - mu) / sigma;
      neg += log_sigma - cppunivariate::dens::log_dged_unit(z, nu);
    }
    return neg;
  }
  void hessian(const double *phi, double *H) const {
    const double mu = phi[0];
    const double sigma = cppunivariate::from_log(phi[1]);
    const double nu = cppunivariate::from_log(phi[2]);
    if (!std::isfinite(sigma) || !std::isfinite(nu) || sigma <= 0.0 ||
        nu <= 0.0) {
      const double nan = std::numeric_limits<double>::quiet_NaN();
      for (int i = 0; i < 9; ++i) H[i] = nan;
      return;
    }
    const double lam = cppunivariate::dens::ged_lambda(nu);
    const double log_lam = std::log(lam);
    const double psi_1 = cppunivariate::special::digamma(1.0 / nu);
    const double psi_3 = cppunivariate::special::digamma(3.0 / nu);
    const double tri_1 = cppunivariate::special::trigamma(1.0 / nu);
    const double tri_3 = cppunivariate::special::trigamma(3.0 / nu);
    const double K = std::log(2.0) - 0.5 * psi_1 + 1.5 * psi_3;
    const double d2C_dln2 = 1.5 / nu * (psi_1 - psi_3) +
                            1.5 / (nu * nu) * (tri_1 - 3.0 * tri_3);
    double S_W_a2 = 0.0, S_W_a = 0.0, S_W = 0.0;
    double S_W_a_up1 = 0.0, S_W_up1 = 0.0, S_W_lin = 0.0;
    for (auto v : x) {
      const double a = v - mu;
      if (a == 0.0) continue;
      const double az = std::fabs(a);
      const double log_w = std::log(az) - phi[1] - log_lam;
      const double W = 0.5 * std::exp(nu * log_w);
      const double u = nu * log_w - K;
      const double up1 = u + 1.0;
      S_W_a2 += W / (a * a);
      S_W_a += W / a;
      S_W += W;
      S_W_a_up1 += W * up1 / a;
      S_W_up1 += W * up1;
      S_W_lin += W * (u * u + u);
    }
    const double dn = static_cast<double>(x.size());
    H[0] = nu * (nu - 1.0) * S_W_a2;
    H[1] = nu * nu * S_W_a;
    H[2] = -nu * S_W_a_up1;
    H[3] = H[1];
    H[4] = nu * nu * S_W;
    H[5] = -nu * S_W_up1;
    H[6] = H[2];
    H[7] = H[5];
    H[8] = dn * d2C_dln2 + S_W_lin -
           (1.0 / (2.0 * nu)) * (tri_1 - 9.0 * tri_3) * S_W;
  }
};

// Keep the unconstrained Cost/Hessian coordinates for density diagnostics.
// Fitting uses log(nu - 1), with the attained face compared separately.
struct GedFitCost {
  span x;
  double divisor = 1.0;
  int dim() const { return 3; }
  double operator()(const double *phi) const {
    double q[3];
    for (int i = 0; i < 3; ++i) q[i] = phi[i];
    q[2] = std::log1p(std::exp(phi[2]));
    return GedCost{x}(q)/divisor;
  }
};

inline GedResult ged_mle_impl(span x, double tol, int maxit, bool finite_only=false) {
  maxit = static_cast<int>(solver_budget(maxit));
  constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
  const std::size_t n = x.size();
  if (n < 2) return {kNaN, kNaN, kNaN, kNaN, 0, GedStatus::InvalidStart};

  const double mean_x = cppunivariate::mean(x);
  double var_x = 0.0;
  for (auto v : x) {
    const double d = v - mean_x;
    var_x += d * d;
  }
  var_x /= static_cast<double>(n - 1);
  double sd_x = std::sqrt(var_x);
  if (!(sd_x > 0.0) || !std::isfinite(sd_x))
    sd_x = norm_detail::moments(x).sd * std::sqrt(static_cast<double>(n) / (n-1.0));
  if (!std::isfinite(sd_x) || sd_x <= 0.0) {
    return {kNaN, kNaN, kNaN, kNaN, 0, GedStatus::InvalidStart};
  }

  // Standardise before optimisation to make tolerances independent of units.
  std::vector<double> z;
  for (double v : x) z.push_back((v - mean_x) / sd_x);
  std::sort(z.begin(), z.end());
  const double dn = static_cast<double>(n);
  const double tie = 1e-8 * dn; // total log-likelihood tie; attained wins.
  const double c = z[n / 2];
  double a = 0.0;
  for (double v : z) a += std::abs(v - c) / dn;
  GedResult best{c, std::sqrt(2.0) * a, 1.0,
                 -dn * (std::log(2.0 * a) + 1.0), 0, GedStatus::Ok};
  double attempted=best.logLik;
  bool accepted=false;
  const double objective_divisor = n>=100000 ? dn : 1.0;
  GedFitCost cost{span{z.data(), z.size()},objective_divisor};
  finite_diff_cost<GedFitCost> fd{cost};
  BfgsControl ctl;
  // BFGS nominates a basin; the final observed-information correction
  // checks accuracy in public coefficient units.
  ctl.grad_tol = 1.220703e-4;
  ctl.maxit = maxit;
  for (double nu0 : {1.5, 2.0, 4.0, 8.0}) {
    const double phi0[3] = {0.0, 0.0, std::log(nu0 - 1.0)};
    auto r = bfgs_minimize(fd, phi0, ctl);
    attempted=std::max(attempted,-r.f*objective_divisor);
    if (!bfgs_candidate_acceptable(r,objective_divisor)) continue;
    accepted=true;
    r.status=BfgsStatus::Ok;
    r.f *= objective_divisor;
    if (std::isfinite(r.f) && -r.f > best.logLik + (finite_only?0:tie)) {
      best = {r.theta[0], std::exp(r.theta[1]), 1.0 + std::exp(r.theta[2]),
              -r.f, r.iterations,
              r.status == BfgsStatus::Ok ? GedStatus::Ok : GedStatus::BfgsFailure};
    }
  }
  if(!accepted && (finite_only || attempted>best.logLik+tie)) best.status=GedStatus::BfgsFailure;
  const double uniform = -dn * std::log(z.back() - z.front());
  if(!finite_only && face_numerical_tie(attempted,uniform,tie)) {
    best.status=GedStatus::BfgsFailure;
    const double face=uniform-dn*std::log(sd_x),ll=best.logLik-dn*std::log(sd_x);
    best.stop_detail=comparison_detail({{mean_x+sd_x*z.front(),mean_x+sd_x*z.back()},face,face,StopModel::Unif},{{mean_x+sd_x*best.mu,sd_x*best.sigma,best.nu},ll,ll,StopModel::None});
    return best;
  }
  if (!finite_only && uniform > attempted + tie) {
    best.logLik = uniform;
    best.status = GedStatus::UniformBoundary;
    best.stop_detail=limit_detail({mean_x+sd_x*z.front(),mean_x+sd_x*z.back()},uniform-dn*std::log(sd_x),StopModel::Unif);
  }
  best.mu = mean_x + sd_x * best.mu;
  best.sigma *= sd_x;
  best.logLik -= dn * std::log(sd_x);
  return best;
}

namespace ged_detail {
struct Maximum {double point;bool converged;};
template <typename F>
inline Maximum maximize(F f,const std::vector<double>& grid,double tol,int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
  double best=grid.front(),value=f(best);bool converged=grid.size()==1;
  for(std::size_t j=0;j<grid.size();++j) {
    const double v=f(grid[j]);if(v>value){value=v;best=grid[j];converged=false;}
    if((j&&v<f(grid[j-1]))||(j+1<grid.size()&&v<f(grid[j+1])))continue;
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

// Same per-observation arithmetic as log_dged_unit, with shape constants
// evaluated once for the whole fit witness rather than once per observation.
inline double conditional_loglik(span x,double mean,double sd,double nu) {
  const double lambda=dens::ged_lambda(nu),logg=std::log(dens::ged_g(nu,lambda));
  const double logsd=std::log(sd);
  ged_shape_detail::Sum ll;
  for(double v:x)ll.add(logg-.5*libm::pow(std::abs(((v-mean)/sd)/lambda),nu)-logsd);
  return ll.value;
}

// With shape above one, the signed residual-power score is strictly
// decreasing in location. Normalize residuals by the sample radius: the
// held scale is a common positive factor and does not enter its sign.
inline double convex_location(span sorted,double nu,int maxit,double tol,double scale) {
  double lo=sorted[0],hi=sorted[sorted.size()-1];
  const double range=hi-lo;
  const auto target=[&](double location) {
    return tol*(scale>0 ? std::max(std::abs(location),scale) : range);
  };
  for (int it=0;it<solver_budget(maxit);++it) {
    const double mid=lo/2+hi/2;
    if (mid==lo || mid==hi ||
        hi-lo<=std::min(target(mid),8*std::numeric_limits<double>::epsilon()*range))
      break;
    const double unit=std::max({std::abs(sorted[0]-mid),
        std::abs(sorted[sorted.size()-1]-mid),std::numeric_limits<double>::denorm_min()});
    CPPUNIV_EXTENDED_REAL score=0;
    for (double v:sorted) {
      const double residual=(v-mid)/unit;
      const double power=libm::pow(std::abs(residual),nu-1);
      score+=residual>0 ? power : -power;
    }
    if (score>0) lo=mid;
    else hi=mid;
  }
  const double mid=lo/2+hi/2;
  return hi-lo<=target(mid) ? mid : NAN;
}

inline GedResult conditional(span x,double nu,double mean,double sd,int maxit=200) {
  maxit = static_cast<int>(solver_budget(maxit));
  const double nan=std::numeric_limits<double>::quiet_NaN();
  if(x.empty())return {nan,nan,nu,nan,0,GedStatus::InvalidStart};
  std::vector<double> y(x.begin(),x.end());for(double v:y)if(!std::isfinite(v))return {nan,nan,nu,nan,0,GedStatus::InvalidStart};std::sort(y.begin(),y.end());
  double m=mean;
  if(std::isnan(m)) {
    if(nu<1) {
      double best=INFINITY;
      const double radius=y.back()-y.front();
      for(double c:y) {
        ged_shape_detail::Sum total;
        for(double v:y) total.add(libm::pow(radius>0 ? std::abs(v-c)/radius : 0,nu));
        const double value=total.value;
        if(value<best){best=value;m=c;}
      }
    }
    else if(nu==1)m=y[y.size()/2];
    else if(nu==2)m=norm_detail::moments(x).mean;
    else {
      m=convex_location({y.data(),y.size()},nu,maxit,1e-10,0);
      if (!std::isfinite(m))
        return {nan,nan,nu,nan,maxit,GedStatus::BfgsFailure};
    }
  }
  double s=sd;
  if(std::isnan(s)) {
    double radius=0;for(double v:y)radius=std::max(radius,std::abs(v-m));
    if(!(radius>0))return {m,0,nu,INFINITY,0,GedStatus::InvalidStart};
    ged_shape_detail::Sum total;for(double v:y)total.add(libm::pow(std::abs(v-m)/radius,nu));const double sum=total.value;
    s=radius*std::exp(std::log(nu*sum/(2*y.size()))/nu)/dens::ged_lambda(nu);
  }
  return {m,s,nu,conditional_loglik({y.data(),y.size()},m,s,nu),0,GedStatus::Ok};
}
}
inline GedResult ged_mle_impl(span x,double tol,int maxit,double mean,double sd,double nu,bool finite_only=false) {
  maxit = static_cast<int>(solver_budget(maxit));
  if(std::isnan(mean)&&std::isnan(sd)&&std::isnan(nu))return ged_mle_impl(x,tol,maxit,finite_only);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  if(!std::isnan(nu)) {
    if(!std::isfinite(nu)||nu<=0)return {nan,nan,nu,nan,0,GedStatus::InvalidShape};
    return ged_detail::conditional(x,nu,mean,sd,maxit);
  }
  if(x.empty()||!(tol>0)||maxit<1)return {nan,nan,nan,nan,0,GedStatus::InvalidStart};
  // With a held mean different from a constant sample, R_p is independent
  // of p. The strictly increasing free-scale profile h(p) therefore has its
  // supremum only at the uniform face, with no finite shape maximizer.
  if(std::isnan(sd) && std::isfinite(mean) && std::isfinite(tol) &&
      std::isfinite(x[0]) && x[0]!=mean &&
      std::all_of(x.begin(),x.end(),[&](double v){return v==x[0];})) {
    const double other=mean+(mean-x[0]);
    const double radius=std::abs(x[0]-mean);
    const double ll=-static_cast<double>(x.size())*(std::log(2.)+std::log(radius));
    GedResult r{mean,nan,nan,ll,0,GedStatus::UniformBoundary};
    r.stop_detail=limit_detail({std::min(x[0],other),std::max(x[0],other)},ll,StopModel::Unif);
    if(r.stop_detail.limit_coef.empty()){r.status=GedStatus::BfgsFailure;return r;}
    const double pad=ged_shape_detail::margin(std::abs(ll),x.size());
    r.stop_detail.loglik_lower=ll-pad;r.stop_detail.loglik_upper=ll+pad;
    r.stop_detail.candidates[0].loglik_lower=ll-pad;r.stop_detail.candidates[0].loglik_upper=ll+pad;
    r.certified=true;return r;
  }
  // For a constant sample at a held/free mean with sd held, the residual
  // penalty vanishes at its unique optimal location. The standardized peak
  // decreases strictly in nu>=1, so the attained Laplace shape is global.
  if(std::isfinite(sd) && sd>0 && std::isfinite(tol) && std::isfinite(x[0]) &&
      (std::isnan(mean) || mean==x[0]) &&
      std::all_of(x.begin(),x.end(),[&](double v){return v==x[0];})) {
    GedResult r{x[0],sd,1,-static_cast<double>(x.size())*(std::log(sd)+std::log(2.)/2),0,GedStatus::Ok};
    r.certified=std::isfinite(r.logLik);r.singleton_proved=r.certified;
    if(!r.certified)r.status=GedStatus::BfgsFailure;
    return r;
  }
  // A power-mean lower bound certifies Laplace when the held scale is
  // sufficiently small. See the derivative bound in README.md.
  if(std::isfinite(sd) && sd>0 && std::isfinite(tol)) {
    const auto moment=ged_shape_detail::moment(x,1,mean,maxit);
    const double threshold=2.25-ged_shape_detail::euler-ged_shape_detail::log2/2;
    if(moment.valid && moment.log_lower-std::log(sd)>
        threshold+ged_shape_detail::margin(std::abs(std::log(sd))+std::abs(moment.log_lower),x.size())) {
      auto r=ged_detail::conditional(x,1,mean,sd,maxit);
      if(r.status!=GedStatus::Ok || !std::isfinite(r.logLik)) {
        r.status=GedStatus::BfgsFailure;return r;
      }
      if(std::isnan(mean)) {
        std::vector<double> sorted(x.begin(),x.end());std::sort(sorted.begin(),sorted.end());
        const double left=sorted[(sorted.size()-1)/2],right=sorted[sorted.size()/2];
        if(left<right) {
          const auto a=ged_detail::conditional(x,1,left,sd,maxit);
          const auto b=ged_detail::conditional(x,1,right,sd,maxit);
          if(!std::isfinite(a.logLik) || !std::isfinite(b.logLik)) {
            r.status=GedStatus::BfgsFailure;return r;
          }
          const double pad=ged_shape_detail::margin(std::max(std::abs(a.logLik),std::abs(b.logLik)),x.size());
          r.status=GedStatus::Nonunique;r.proved_tie=true;
          r.stop_detail=comparison_detail({{left,sd,1},a.logLik-pad,a.logLik+pad},
              {{right,sd,1},b.logLik-pad,b.logLik+pad});
          r.stop_detail.loglik_upper=std::max(a.logLik,b.logLik)+pad;
          return r;
        }
      }
      r.certified=true;r.singleton_proved=true;return r;
    }
  }
  std::vector<double> grid;for(double t=-12;t<=12;t+=.4)grid.push_back(t);
  auto profile=[&](double t){return ged_detail::conditional(x,1+std::exp(t),mean,sd,maxit);};
  const auto optimum=ged_detail::maximize([&](double a){return profile(a).logLik;},grid,1e-8,maxit);
  if(!optimum.converged || (finite_only && optimum.point>=grid.back()-1e-8))return {nan,nan,nan,nan,maxit,GedStatus::BfgsFailure};
  auto best=profile(optimum.point);const auto laplace=ged_detail::conditional(x,1,mean,sd,maxit);const double tie=1e-8*x.size();
  if(!finite_only && face_numerical_tie(laplace.logLik,best.logLik,tie)) {
    best.status=GedStatus::BfgsFailure;
    best.stop_detail=comparison_detail({{laplace.mu,laplace.sigma,laplace.nu},laplace.logLik,laplace.logLik,StopModel::None},{{best.mu,best.sigma,best.nu},best.logLik,best.logLik,StopModel::None});return best;
  }
  if(laplace.logLik>=best.logLik-(finite_only?0:tie))best=laplace;
  const auto mm=std::minmax_element(x.begin(),x.end());
  const double m=std::isnan(mean)?*mm.first/2+*mm.second/2:mean;
  const double radius=std::max(std::abs(*mm.first-m),std::abs(*mm.second-m));
  const double r=std::isnan(sd)?radius:std::sqrt(3.0)*sd;
  double uniform=-INFINITY;
  if(r>0 && radius<=r) {
    uniform=-static_cast<double>(x.size())*std::log(2*r);
    if(!std::isnan(sd)&&radius==r) {
      double left=0,right=0;for(double v:x){left+=v==m-r;right+=v==m+r;}
      uniform-=std::exp(-0.5772156649015328606)*(std::isnan(mean)?2*std::sqrt(left*right):left+right);
    }
  }
  if(!finite_only && face_numerical_tie(best.logLik,uniform,tie)) {
    best.status=GedStatus::BfgsFailure;
    best.stop_detail=comparison_detail({{m-r,m+r},uniform,uniform,StopModel::Unif},{{best.mu,best.sigma,best.nu},best.logLik,best.logLik,StopModel::None});return best;
  }
  if(!finite_only && uniform>best.logLik+tie){best.logLik=uniform;best.status=GedStatus::UniformBoundary;best.stop_detail=limit_detail({m-r,m+r},uniform,StopModel::Unif);}
  return best;
}

// Preserve an existing numerical stop, with a conservative global upper bound
// and a separately evaluated finite witness. This does not promote a legacy
// search result or its uniform-face comparison into a certificate.
inline void ged_failure_bounds(GedResult& r,span x,double mean,double sd,double tol,int maxit) {
  if((r.status!=GedStatus::BfgsFailure && r.status!=GedStatus::UniformUnresolved) || !r.stop_detail.candidates.empty() ||
      !(tol>0) || !std::isfinite(tol) || maxit<1 ||
      !ged_shape_detail::input(x,mean,sd,1))return;
  const auto interior=ged_shape_detail::interval(x,1,2,mean,sd,maxit);
  const auto beyond=ged_shape_detail::tail(x,2,mean,sd,maxit);
  if(interior.valid && beyond.valid)
    r.stop_detail.loglik_upper=std::max(interior.upper,beyond.upper);
  else r.stop_detail.loglik_upper=INFINITY;
  const auto witness=(std::isfinite(r.mu) && r.sigma>0 && std::isfinite(r.sigma) && r.nu>=1 && std::isfinite(r.nu))?
      ged_detail::conditional(x,r.nu,r.mu,r.sigma,maxit):ged_detail::conditional(x,1,mean,sd,maxit);
  if(witness.status==GedStatus::Ok && witness.sigma>0 && std::isfinite(witness.logLik)) {
    const double pad=ged_shape_detail::margin(std::abs(witness.logLik),x.size())*(1+witness.nu);
    r.stop_detail.candidates.push_back({{witness.mu,witness.sigma,witness.nu},witness.logLik-pad,witness.logLik+pad});
    r.stop_detail.loglik_lower=witness.logLik-pad;
    if(r.stop_detail.loglik_upper<witness.logLik+pad)r.stop_detail.loglik_upper=INFINITY;
  }
}

// Certify a selected free-scale uniform face. The signed tail theorem closes
// nu>=n; every finite segment in [1,n] must lie strictly below the face.
// Failure is terminal, with the popped and queued bounds retained.
inline void ged_uniform_certificate(GedResult& r,span x,double mean,double tol,int maxit) {
  if(r.status!=GedStatus::UniformBoundary || r.certified)return;
  if(!(tol>0) || !std::isfinite(tol) || maxit<1 ||
      !ged_shape_detail::input(x,mean,NAN,1))return;
  double radius=0;
  std::vector<double> coefficients;
  if(std::isfinite(mean)) {
    double farthest=x[0];
    for(double v:x)if(std::abs(v-mean)>radius){radius=std::abs(v-mean);farthest=v;}
    const double other=mean+(mean-farthest);
    coefficients={std::min(farthest,other),std::max(farthest,other)};
  } else {
    const auto mm=std::minmax_element(x.begin(),x.end());
    radius=*mm.second/2-*mm.first/2;
    coefficients={*mm.first,*mm.second};
  }
  const double n=static_cast<double>(x.size());
  const double face=-n*(std::isfinite(mean)
      ? ged_shape_detail::log2+std::log(radius)
      : distributions::unif_log_distance(coefficients[1],coefficients[0]));
  const double pad=ged_shape_detail::margin(std::abs(face),n)*(1+n);
  // Recover endpoints directly from observations, not a rounded inverse of
  // the optimizer's normalization. A selected uniform must contain the data.
  auto original=limit_detail(coefficients,face,StopModel::Unif);
  if(!(radius>=std::numeric_limits<double>::min()) || !std::isfinite(face) ||
      original.limit_coef.empty() || !std::all_of(x.begin(),x.end(),[&](double v){return coefficients[0]<=v && v<=coefficients[1];})) {
    r.status=GedStatus::BfgsFailure;r.stop_detail={};
    r.stop_detail.loglik_upper=INFINITY;return;
  }
  auto stopped=[&](bool budget,double upper) {
    r.status=GedStatus::BfgsFailure;r.certified=false;r.stop_detail=original;
    // A face is a witness, never the selected answer on a certificate stop.
    r.stop_detail.limit_coef.clear();r.stop_detail.limit_loglik=NAN;
    r.stop_detail.limit_model=StopModel::None;
    r.stop_detail.budget_exhausted=budget;
    r.stop_detail.loglik_lower=face-pad;
    r.stop_detail.loglik_upper=upper;
  };
  for(auto& candidate:original.candidates) {
    candidate.loglik_lower=face-pad;candidate.loglik_upper=face+pad;
  }
  struct Segment {double lo,hi,upper;};
  std::vector<Segment> pending;
  pending.push_back({1,std::max(1.,n),INFINITY});
  const auto cap=certificate_budget(maxit);
  std::int64_t work=0;
  while(!pending.empty()) {
    const auto segment=pending.back();
    if(work>=cap) {
      double upper=face+pad;
      for(const auto& v:pending)upper=std::max(upper,v.upper);
      stopped(true,upper);return;
    }
    pending.pop_back();++work;
    const auto bound=ged_shape_detail::interval(x,segment.lo,segment.hi,mean,NAN,maxit);
    if(!bound.valid){stopped(false,INFINITY);return;}
    if(bound.upper<face-pad)continue;
    const double mid=segment.lo/2+segment.hi/2;
    if(mid==segment.lo || mid==segment.hi){stopped(false,INFINITY);return;}
    pending.push_back({mid,segment.hi,bound.upper});
    pending.push_back({segment.lo,mid,bound.upper});
  }
  r.certified=true;r.stop_detail=original;
  r.stop_detail.loglik_lower=face-pad;r.stop_detail.loglik_upper=face+pad;
}

#include "shape_certificate.hpp"

} // namespace cppunivariate
#include "accuracy.hpp"
namespace cppunivariate {
// Keep local convergence separate from the global/accuracy certificate.
inline GedResult ged_uncertified(GedResult certificate,span x,double tol,int maxit,
    double mean,double sd,double nu) {
  if (certificate.status==GedStatus::Ok) {
    // A global shape comparison does not set local coefficient accuracy.
    if (!ged_local_accuracy(certificate,x,mean,sd,nu,tol,maxit)) {
      certificate.status=GedStatus::TransformFailure;
      certificate.certified=false;
    } else {
      certificate.logLik=ged_detail::conditional_loglik(x,certificate.mu,certificate.sigma,certificate.nu);
    }
    return certificate;
  }
  if(certificate.status==GedStatus::UniformBoundary ||
      certificate.status==GedStatus::InvalidStart || certificate.status==GedStatus::InvalidShape ||
      (certificate.status==GedStatus::TransformFailure && certificate.search_failed) ||
      certificate.proved_tie)return certificate;
  // Knot enumeration is the search itself, not a dispensable certificate.
  const auto n=static_cast<std::int64_t>(x.size());
  if(nu<1 && std::isnan(mean) && n>0 && n>enumeration_budget(maxit)/(2*n))return certificate;
  auto searched=ged_mle_impl(x,tol,maxit,mean,sd,nu,true);
  if(searched.status!=GedStatus::Ok || !(searched.sigma>0 && searched.nu>0) ||
      !std::isfinite(searched.mu+searched.sigma+searched.nu+searched.logLik))return certificate;
  if(!ged_local_accuracy(searched,x,mean,sd,nu,tol,maxit)){searched.status=GedStatus::TransformFailure;searched.certified=false;return searched;}
  const double ll=ged_detail::conditional_loglik(x,searched.mu,searched.sigma,searched.nu);
  if(std::isfinite(nu) && nu>1) {
    const double lambda=dens::ged_lambda(nu);
    ged_shape_detail::Sum location,scale_score;
    for(double v:x) {
      const double d=v-searched.mu;
      const double W=.5*libm::pow(std::abs(d/searched.sigma)/lambda,nu);
      if(d!=0)location.add(nu*W*(searched.sigma/d));
      scale_score.add(nu*W-1);
    }
    const double score=std::hypot(std::isnan(mean)?location.value:0,
        std::isnan(sd)?scale_score.value:0);
    if(!(score<1e-3))return certificate;
  }
  const double margin=2048*std::numeric_limits<double>::epsilon()*(x.size()+std::abs(ll)+std::abs(searched.logLik))*(1+searched.nu);
  if(!std::isfinite(ll) ||
      certificate.stop_detail.loglik_lower>ll+margin)return certificate;
  searched.logLik=ll;searched.certified=false;searched.stop_detail=certificate.stop_detail;return searched;
}

// A fit, or every point of a proved tie, whose estimated shape is the lower bound.
inline bool at_shape_bound(const GedResult& r) {
  if(r.status==GedStatus::Ok)return r.nu==kGedNuLower;
  const auto& tied=r.stop_detail.candidates;
  return r.proved_tie && !tied.empty() && std::all_of(tied.begin(),tied.end(),
      [](const FitCandidate& c){return c.coef.size()==3 && c.coef[2]==kGedNuLower;});
}

inline void ged_tie_payload(GedResult& result, span x, double held_sd) {
  if (!result.proved_tie || result.stop_detail.candidates.size() != 2) return;
  const auto& first = result.stop_detail.candidates[0].coef;
  const auto& second = result.stop_detail.candidates[1].coef;
  std::vector<double> sorted(x.begin(),x.end());
  std::sort(sorted.begin(),sorted.end());
  if (first[2] == 1) {
    // At the certified Laplace shape the absolute-deviation objective has
    // exactly the closed median interval and its profile is constant there.
    Box piece;
    piece.axes = {interval(sorted[(sorted.size()-1)/2],sorted[sorted.size()/2],true,true),
                  fixed(first[1]),fixed(1)};
    piece.axes[1].range.lower_rounded = piece.axes[1].range.upper_rounded = std::isnan(held_sd);
    result.maximizers.dimension = 3;
    if (result.maximizers.add_box(piece) == MaxsetStatus::Ok) {
      auto middle = result.stop_detail.candidates[0];
      middle.coef[0] = interval_midpoint(sorted[(sorted.size()-1)/2],sorted[sorted.size()/2]);
      result.stop_detail.candidates.insert(result.stop_detail.candidates.begin(),std::move(middle));
    }
  } else if (first[2] < 1 && std::isfinite(held_sd) && sorted.front() < sorted.back() &&
      sorted.size()%2 == 0 && sorted[sorted.size()/2-1] == sorted.front() &&
      sorted[sorted.size()/2] == sorted.back()) {
    // For two equally frequent knots the power loss is strictly concave
    // between the knots and strictly increases away from them.
    if (second[0] < first[0]) std::swap(result.stop_detail.candidates[0],result.stop_detail.candidates[1]);
    const std::array<Point,2> points{Point{{{first[0],held_sd,first[2]}},{}},
                                      Point{{{second[0],held_sd,second[2]}},{}}};
    result.maximizers.dimension = 3;
    result.maximizers.arbitrary_choice = true;
    result.maximizers.add_points({points.data(),points.size()});
  }
  // A set is published only where a proof excludes every other maximizer.
  if (result.maximizers.size) result.certified = true;
  const std::size_t selected = result.maximizers.size ? 0 :
      better_candidate(result.stop_detail, [](const FitCandidate&) { return true; });
  const auto& c = result.stop_detail.candidates[selected].coef;
  result.comparison_logLik = ged_detail::conditional_loglik(
      {sorted.data(),sorted.size()}, c[0], c[1], c[2]);
}

inline GedResult ged_mle(span x,double tol=1e-10,int maxit=200) {
  if(!(tol>0 && std::isfinite(tol)) || maxit<1 || x.empty() || !std::all_of(x.begin(),x.end(),[](double v){return std::isfinite(v);}))return {NAN,NAN,NAN,NAN,0,GedStatus::InvalidStart};

  if(!x.empty() && tol>0 && std::isfinite(tol) && maxit>0 && std::isfinite(x[0]) &&
      true && std::all_of(x.begin(),x.end(),[&](double v){return v==x[0];}))
    return {NAN,0,NAN,INFINITY,0,GedStatus::Unbounded};

  auto result = [&]() -> GedResult {
  maxit = static_cast<int>(solver_budget(maxit));
  auto r=ged_shape_certificate(x,tol,maxit,NAN,NAN);
  ged_uniform_certificate(r,x,NAN,tol,maxit);
  ged_failure_bounds(r,x,NAN,NAN,tol,maxit);
  r=ged_uncertified(r,x,tol,maxit,NAN,NAN,NAN);
  if(at_shape_bound(r)) r.restricted|=16u;
  return r;

  }();
  ged_tie_payload(result, x, NAN);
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
    if(evaluated && detail.limit_model==StopModel::Unif && std::isfinite(sum)) {
      for(auto& candidate:detail.candidates) {
        if(candidate.model!=detail.limit_model)continue;
        candidate.coef=coef;
        if(sum<candidate.loglik_lower || sum>candidate.loglik_upper)
          candidate.loglik_lower=candidate.loglik_upper=sum;
      }
    }
    if(evaluated) {detail.limit_loglik=sum;
      if(!std::isfinite(sum))result.status=GedStatus::TransformFailure;}
  }
  return result;
}
inline GedResult ged_mle(span x,double tol,int maxit,double mean,double sd,double nu) {
  if((!std::isnan(mean)&&!std::isfinite(mean)) || (!std::isnan(sd)&&!(sd>0&&std::isfinite(sd))) || (!std::isnan(nu)&&!(nu>0&&std::isfinite(nu))))return {NAN,NAN,NAN,NAN,0,GedStatus::InvalidShape};

  if(!(tol>0 && std::isfinite(tol)) || maxit<1 || x.empty() || !std::all_of(x.begin(),x.end(),[](double v){return std::isfinite(v);}))return {NAN,NAN,NAN,NAN,0,GedStatus::InvalidStart};

  if(!x.empty() && tol>0 && std::isfinite(tol) && maxit>0 && std::isfinite(x[0]) &&
      std::isnan(sd) && (std::isnan(mean)||mean==x[0]) && std::all_of(x.begin(),x.end(),[&](double v){return v==x[0];}))
    return {NAN,0,NAN,INFINITY,0,GedStatus::Unbounded};

  auto result = [&]() -> GedResult {
  maxit = static_cast<int>(solver_budget(maxit));
  auto r=std::isnan(nu)?ged_shape_certificate(x,tol,maxit,mean,sd):ged_conditional_certificate(x,tol,maxit,mean,sd,nu);
  if(std::isnan(nu) && std::isfinite(sd) && r.status==GedStatus::UniformBoundary) {
    // No held-sd uniform escape is certified by this search. Strictly interior
    // observations admit finite shapes above the unpenalized face; rounded
    // endpoints cannot justify a discontinuous penalty. Remove the unproved
    // face payload and retain an evaluated witness plus conservative bounds.
    r.status=GedStatus::UniformUnresolved;r.stop_detail={};
  }
  if(std::isnan(nu) && std::isnan(sd))ged_uniform_certificate(r,x,mean,tol,maxit);
  if(std::isnan(nu))ged_failure_bounds(r,x,mean,sd,tol,maxit);
  r=ged_uncertified(r,x,tol,maxit,mean,sd,nu);
  if (r.status==GedStatus::Ok && !std::isnan(nu)) r.singleton_proved=r.certified;
  if(std::isnan(nu) && at_shape_bound(r)) r.restricted|=16u;
  return r;

  }();
  ged_tie_payload(result, x, sd);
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
    if(evaluated && detail.limit_model==StopModel::Unif && std::isfinite(sum)) {
      for(auto& candidate:detail.candidates) {
        if(candidate.model!=detail.limit_model)continue;
        candidate.coef=coef;
        if(sum<candidate.loglik_lower || sum>candidate.loglik_upper)
          candidate.loglik_lower=candidate.loglik_upper=sum;
      }
    }
    if(evaluated) {detail.limit_loglik=sum;
      if(!std::isfinite(sum))result.status=GedStatus::TransformFailure;}
  }
  return result;
}

inline bool family_point(const GedResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 3 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]) && c.coef[1] > 0 && c.coef[2] > 0;
}
// Proved ties (Laplace median intervals, reflected knots) list exact-location
// maxima (sample points) with their conditional scale; their bounds pad the
// conditional log likelihood, which the binding evaluates with
// ged_detail::conditional_loglik as an Ok conditional fit does. Unproved
// comparisons list search roots and faces with bounds only.
inline bool accurate_point(const GedResult& r, const FitCandidate& c) {
  return r.proved_tie && family_point(r, c);
}

inline FitOutcome outcome(const GedResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.status != GedStatus::Ok && r.stop_detail.budget_exhausted) return FitOutcome::budget();
  if (r.status != GedStatus::Ok && r.status != GedStatus::UniformUnresolved && r.stop_detail.comparison_tie) {
    if (r.maximizers.size) return FitOutcome::estimate(r.certified, false);
    const auto selected = comparison_outcome_of(r);
    return selected.kind == OutcomeKind::Estimate ? FitOutcome::undetermined() : selected;
  }
  switch (r.status) {
    case GedStatus::Ok: return r.stop_detail.comparison_tie ? FitOutcome::undetermined()
                                                               : r.singleton_proved ? FitOutcome::singleton(r.certified) : FitOutcome::unknown_cardinality(r.certified);
    case GedStatus::BfgsFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case GedStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case GedStatus::InvalidStart: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case GedStatus::UniformBoundary: return FitOutcome::limit(r.certified);
    case GedStatus::InvalidShape: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case GedStatus::Nonunique: return FitOutcome::failure(OutcomeReason::Unresolved);
    case GedStatus::UniformUnresolved: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case GedStatus::TransformFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}


}  // namespace cppunivariate
