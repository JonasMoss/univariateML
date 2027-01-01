// Inverse Burr is the reciprocal of a Burr with reciprocal scale.
#pragma once
#include "../../core/libm.hpp"
#include "../../core/outcome.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/transformed_location.hpp"
#include "../burr/mle.hpp"
#include "../invweibull/mle.hpp"
#include "../invweibull/dpqr.hpp"
#include "../power/mle.hpp"
namespace cppunivariate {
namespace burr_fixed_detail {
enum class InvBurrStatus { Ok = 0, AllLeOne, InvalidInit, IterationFailure };

struct InvBurrResult {
  double shape1;
  double shape2;
  double logLik;
  int iterations;
  InvBurrStatus status;
};

inline InvBurrResult invburr_mle(span x, double tol, int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
  constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
  const std::size_t n = x.size();
  if (n == 0) return {0.0, 0.0, kNaN, 0, InvBurrStatus::InvalidInit};

  bool all_le_one = true;
  for (auto v : x) {
    if (!(v > 0.0) || !std::isfinite(v) || !std::isfinite(1.0 / v))
      return {kNaN, kNaN, kNaN, 0, InvBurrStatus::InvalidInit};
    if (v > 1.0) all_le_one = false;
  }
  if (all_le_one)
    return {kNaN, kNaN, kNaN, 0, InvBurrStatus::AllLeOne};

  std::vector<double> invx(n);
  double sum_log_invx = 0.0;
  for (std::size_t i = 0; i < n; ++i) {
    invx[i] = 1.0 / x[i];
    sum_log_invx += std::log(invx[i]);
  }
  const double c0 = burr_mle_start(span{invx.data(), n}, true,maxit);
  BurrMLE res = burr_mle_core(span{invx.data(), n}, c0, tol, maxit);
  if (res.status != BurrStatus::Ok) {
    return {kNaN, kNaN, kNaN, res.iterations, InvBurrStatus::IterationFailure};
  }

  const double shape1 = res.shape1;
  const double shape2 = res.shape2;
  // Change-of-variables Jacobian; reuse the checked Burr likelihood.
  const double logLik = res.logLik + 2.0 * sum_log_invx;
  if (!std::isfinite(logLik))
    return {kNaN, kNaN, kNaN, res.iterations, InvBurrStatus::IterationFailure};
  return {shape1, shape2, logLik, res.iterations, InvBurrStatus::Ok};
}


} // namespace burr_fixed_detail

struct InvBurrCost {
  span x;
  int dim() const { return 2; }
  double operator()(const double *theta) const {
    const double k = theta[0];
    const double c = theta[1];
    if (!(k > 0.0 && c > 0.0)) return std::numeric_limits<double>::infinity();
    const double n = static_cast<double>(x.size());
    double S_lx = 0.0, S_l1py = 0.0;
    for (auto v : x) {
      if (v <= 0.0) return std::numeric_limits<double>::infinity();
      const double lx = std::log(v);
      S_lx += lx;
      S_l1py += burr_softplus(c * lx);
    }
    return -n * (std::log(k) + std::log(c)) - (k * c - 1.0) * S_lx +
           (k + 1.0) * S_l1py;
  }
  void gradient(const double *theta, double *g) const {
    const double k = theta[0];
    const double c = theta[1];
    const double n = static_cast<double>(x.size());
    double S_lx = 0.0, S_l1py = 0.0, S_y_lx_over_1py = 0.0;
    for (auto v : x) {
      const double lx = std::log(v);
      const double z = c * lx;
      if (z > 350.0) {
        S_lx += lx;
        S_l1py += burr_softplus(z);
        S_y_lx_over_1py += lx / (1.0 + std::exp(-z));
        continue;
      }
      const double y = std::exp(z);
      S_lx += lx;
      S_l1py += std::log1p(y);
      S_y_lx_over_1py += y * lx / (1.0 + y);
    }
    g[0] = -n / k - c * S_lx + S_l1py;
    g[1] = -n / c - k * S_lx + (k + 1.0) * S_y_lx_over_1py;
  }
  void hessian(const double *theta, double *H) const {
    const double k = theta[0];
    const double c = theta[1];
    const double n = static_cast<double>(x.size());
    double H_cc_acc = 0.0, H_kc_acc = 0.0;
    for (auto v : x) {
      const double lx = std::log(v);
      const double z = c * lx;
      if (z > 350.0) {
        const double e = std::exp(-z);
        H_cc_acc += (k + 1.0) * lx * lx * e / ((1.0 + e) * (1.0 + e));
        H_kc_acc += -lx * e / (1.0 + e);
        continue;
      }
      const double y = std::exp(z);
      const double yp1 = 1.0 + y;
      H_cc_acc += (k + 1.0) * y * lx * lx / (yp1 * yp1);
      H_kc_acc += -lx / yp1;
    }
    H[0] = n / (k * k);
    H[1] = H_kc_acc;
    H[2] = H_kc_acc;
    H[3] = n / (c * c) + H_cc_acc;
  }
};


enum class InvBurrStatus { Ok = 0, InvWeibullBoundary, PowerBoundary, InvalidInit, IterationFailure, AllLeOne, Unbounded, CertificateTie, CertificateBudget, NumericalFailure };
struct InvBurrResult {
  double shape1, shape2, scale, logLik;
  int iterations;
  InvBurrStatus status;
  StopDetail stop_detail{};
  bool certified=true; bool singleton_proved = false;
};
// Reciprocal transport applies to diagnostics as well as successful fits.
inline StopDetail invburr_stop_detail(StopDetail detail,double jacobian,double endpoint=NAN) {
  for(auto& candidate:detail.candidates) {
    if(candidate.model==StopModel::Pareto) {
      candidate.model=StopModel::Power;
      const double b=std::isfinite(endpoint)?endpoint:1/candidate.coef[1];
      std::swap(candidate.coef[0],candidate.coef[1]);
      candidate.coef[0]=b;
    } else if(candidate.model==StopModel::Weibull) {
      candidate.model=StopModel::InvWeibull;candidate.coef[1]=1/candidate.coef[1];
    } else if(candidate.coef.size()==3)candidate.coef[2]=1/candidate.coef[2];
    candidate.loglik_lower+=jacobian;candidate.loglik_upper+=jacobian;
  }
  detail.loglik_lower+=jacobian;detail.loglik_upper+=jacobian;
  detail.segment_loglik_upper+=jacobian;
  detail.limit_loglik+=jacobian;
  return detail;
}
inline InvBurrResult invburr_mle(span x, double tol=1e-10, int maxit=1000) {
  if(tol>0 && std::isfinite(tol) && maxit>0 && !x.empty() && std::isfinite(x[0]) && x[0]>0 &&
      std::all_of(x.begin(),x.end(),[&](double v){return v==x[0];}))
    return {NAN,NAN,NAN,NAN,0,InvBurrStatus::Unbounded};

  maxit = static_cast<int>(solver_budget(maxit));
  double jacobian = 0.0, maximum = 0.0;
  for (double v : x) {
    if (!(v > 0.0) || !std::isfinite(v)) {
      const double nan = std::numeric_limits<double>::quiet_NaN();
      return {nan,nan,nan,nan,0,InvBurrStatus::InvalidInit};
    }
    if (!std::isfinite(1.0/v)) {
      const double nan = std::numeric_limits<double>::quiet_NaN();
      return {nan,nan,nan,nan,0,InvBurrStatus::NumericalFailure};
    }
    jacobian -= 2.0*std::log(v);
    maximum=std::max(maximum,v);
  }
  // Rounding the reciprocals moves each log by about 1e-16, which changes the
  // coefficients by more than the default tolerance when the log spread is
  // below 1e-6 (it distorts a spread of 1e-16 by 11.6%, and can merge distinct
  // values into artificial ties). Then the certificate works on -log(x)
  // relative to an anchor, without the reciprocal vector.
  double spread = 0.0;
  for (double v : x) spread = std::max(spread, std::abs(v - x[0]) / x[0]);
  const bool reflect = spread <= 1e-6;
  std::vector<double> reciprocal;
  if (!reflect) {
    for (double v : x) reciprocal.push_back(1.0/v);
    // Division can merge distinct binary64 observations. Such artificial
    // ties must not supply a constant-sample or tied-endpoint certificate.
    std::vector<std::size_t> order;
    for(std::size_t i=0;i<x.size();++i)order.push_back(i);
    std::sort(order.begin(),order.end(),[&](std::size_t i,std::size_t j){return x[i]<x[j];});
    for(std::size_t i=1;i<order.size();++i)
      if(x[order[i]]!=x[order[i-1]] && reciprocal[order[i]]==reciprocal[order[i-1]]) {
        const double nan = std::numeric_limits<double>::quiet_NaN();
        return {nan,nan,nan,nan,0,InvBurrStatus::NumericalFailure};
      }
  }
  auto r = reflect ? burr_mle_certified(x,tol,maxit,-1,true)
    : burr_mle_certified(span{reciprocal.data(),reciprocal.size()},tol,maxit);
  InvBurrStatus status = InvBurrStatus::Ok;
  if (r.status == BurrStatus::WeibullBoundary) status = InvBurrStatus::InvWeibullBoundary;
  if (r.status == BurrStatus::Unbounded) status = InvBurrStatus::Unbounded;
  if (r.status == BurrStatus::ParetoBoundary) status = InvBurrStatus::PowerBoundary;
  if (r.status == BurrStatus::InvalidInit) status = InvBurrStatus::InvalidInit;
  if (r.status == BurrStatus::IterationFailure) status = InvBurrStatus::IterationFailure;
  if (r.status == BurrStatus::CertificateTie) status = InvBurrStatus::CertificateTie;
  if (r.status == BurrStatus::CertificateBudget) status = InvBurrStatus::CertificateBudget;
  if (r.status == BurrStatus::NumericalFailure) status = InvBurrStatus::NumericalFailure;
  // A face carries its limiting scale, not a finite Burr coefficient.
  // Reciprocation transports the certificate and its checked likelihood.
  // Keep the power endpoint exactly at the original sample maximum;
  // a reciprocal round trip can otherwise move it by one ulp.
  const double scale = status==InvBurrStatus::PowerBoundary ? maximum : 1.0/r.scale;
  double logLik = r.logLik+jacobian;
  // Face likelihoods at the returned coefficients, on the original sample.
  if (reflect && (status==InvBurrStatus::InvWeibullBoundary || status==InvBurrStatus::PowerBoundary)) {
    transformed_detail::Sum ll;
    const double c=status==InvBurrStatus::PowerBoundary?r.stop_detail.limit_coef[0]:r.shape2;
    for(double v:x){
      if(status==InvBurrStatus::InvWeibullBoundary){
        const double w=-c*transformed_detail::log_ratio(v,scale);
        ll.push(std::log(c)-std::log(v)+w-std::exp(w));
      } else ll.push(std::log(c)-std::log(v)+c*transformed_detail::log_ratio(v,maximum));
    }
    logLik=ll.get();
  }
  if ((status == InvBurrStatus::Ok || status == InvBurrStatus::InvWeibullBoundary ||
       status == InvBurrStatus::PowerBoundary) &&
      (!(scale>0) || !std::isfinite(scale) || !std::isfinite(logLik))) {
    const double nan = std::numeric_limits<double>::quiet_NaN();
    return {nan,nan,nan,nan,r.iterations,InvBurrStatus::NumericalFailure};
  }
  InvBurrResult out{r.shape1,r.shape2,scale,logLik,r.iterations,status};
  out.certified=r.certified;
  out.singleton_proved=r.singleton_proved && (reflect ||
      std::all_of(x.begin(),x.end(),[](double v){return libm::fma(v,1/v,-1.)==0;}));
  bool accuracy_failed=false;
  if(out.status==InvBurrStatus::Ok&&!out.certified&&!burr_local_accuracy(x,out.shape1,out.shape2,out.scale,{{true,true,true}},tol,maxit,true,0,out.stop_detail)){out.status=InvBurrStatus::NumericalFailure;accuracy_failed=true;}
  if(out.status==InvBurrStatus::Ok&&!out.certified){out.logLik=burr_local_loglik(x,out.shape1,out.shape2,out.scale,true);if(!std::isfinite(out.logLik))out.status=InvBurrStatus::NumericalFailure;}
  const double accuracy_noise=out.stop_detail.conditioning_bound;
  out.stop_detail=invburr_stop_detail(r.stop_detail,jacobian,maximum);
  if(reflect&&(status==InvBurrStatus::InvWeibullBoundary||status==InvBurrStatus::PowerBoundary))out.stop_detail.limit_loglik=logLik;
  if(accuracy_failed)record_accuracy(out,tol,{out.shape1,out.shape2,out.scale},{out.shape1,out.shape2,out.scale},accuracy_noise);
  if(status==InvBurrStatus::PowerBoundary)out.stop_detail.limit_coef={maximum,r.stop_detail.limit_coef[0]};
  if(status==InvBurrStatus::InvWeibullBoundary)out.stop_detail.limit_coef={r.stop_detail.limit_coef[0],1/r.stop_detail.limit_coef[1]};
  for(auto& c:out.stop_detail.candidates) {
    if(c.model!=StopModel::InvWeibull || !valid_stop_coefficients(c.model,c.coef))continue;
    transformed_detail::Sum ll;
    for(double v:x)ll.push(distributions::dinvweibull(v,c.coef[0],c.coef[1],true));
    const double value=ll.get();
    if(std::isfinite(value) && (value<c.loglik_lower || value>c.loglik_upper))
      c.loglik_lower=c.loglik_upper=value;
  }
  return out;
}

inline InvBurrResult invburr_mle_holds(span x,double a,double b,double s,double tol,int maxit);
// Share the certified reciprocal path with the held-parameter dispatcher.
inline InvBurrResult invburr_mle_fixed_scale(span x, double scale,
    double tol = 1e-10, int maxit = 1000) {
  maxit = static_cast<int>(solver_budget(maxit));
  if(!(scale>0)||!std::isfinite(scale))
    return {NAN,NAN,scale,NAN,0,InvBurrStatus::InvalidInit};
  return invburr_mle_holds(x,NAN,NAN,scale,tol,maxit);
}
} // namespace cppunivariate

namespace cppunivariate {

inline InvBurrResult invburr_mle_holds(span x,double a,double b,double s,double tol=1e-10,int maxit=1000){
  maxit = static_cast<int>(solver_budget(maxit));
 if(std::isfinite(a) && a>0) {
   const auto r=transformed_detail::location_fit(x,b,s,a,false,-1,tol,maxit);
   InvBurrResult out{a,r.shape,r.scale,r.ll,0,r.status==0?InvBurrStatus::Ok:
     r.status==1?InvBurrStatus::InvalidInit:r.status==2?InvBurrStatus::Unbounded:InvBurrStatus::NumericalFailure};
   out.certified=r.certified;out.singleton_proved=true;
   if(out.status==InvBurrStatus::Ok&&!out.certified) {
     if(!burr_local_accuracy(x,out.shape1,out.shape2,out.scale,{{false,std::isnan(b),std::isnan(s)}},tol,maxit,true,0,out.stop_detail)){out.status=InvBurrStatus::NumericalFailure;record_accuracy(out,tol,{out.shape1,out.shape2,out.scale},{0,std::isnan(b)?out.shape2:0,std::isnan(s)?out.scale:0});}
     else {out.logLik=burr_local_loglik(x,out.shape1,out.shape2,out.scale,true);if(!std::isfinite(out.logLik))out.status=InvBurrStatus::NumericalFailure;}
   }
   return out;
 }
 if(std::isnan(a)&&std::isnan(b)&&std::isnan(s))
   return invburr_mle(x,tol,maxit);
 const bool scale_only=std::isnan(a)&&std::isnan(b)&&!std::isnan(s);
 if(scale_only) {
   // Work at the original held scale to avoid rounding reciprocals before
   // checking the signed profile bracket and the coefficient enclosure.
   const auto root=burr_cert_detail::scale_fit(x,s,tol,maxit,true);
   if(root.outcome==burr_cert_detail::Outcome::Finite)
     return {root.k,root.c,s,root.logLik,root.profiles,InvBurrStatus::Ok,root.stop_detail,true,true};
   if(root.outcome==burr_cert_detail::Outcome::Unbounded)
     return {NAN,NAN,s,INFINITY,0,InvBurrStatus::Unbounded,root.stop_detail};
   if(root.outcome==burr_cert_detail::Outcome::Pareto) {
     auto detail=root.stop_detail;
     detail.limit_coef={s,detail.limit_coef[0]};detail.limit_model=StopModel::Power;
     detail.candidates[0].coef=detail.limit_coef;detail.candidates[0].model=StopModel::Power;
     // Reciprocity preserves the ratio of the endpoint densities.
     if(std::find(x.begin(),x.end(),s)!=x.end())
       attach_endpoint_factor(detail,-std::log(2.));
     return {NAN,NAN,s,detail.limit_loglik,root.profiles,InvBurrStatus::AllLeOne,detail};
   }
 }
 std::vector<double> y;double jac=0;
 for(double v:x){
   if(!(v>0)||!std::isfinite(v))return {NAN,NAN,s,NAN,0,InvBurrStatus::InvalidInit};
   if(!std::isfinite(1/v)||!(1/v>0))return {NAN,NAN,s,NAN,0,InvBurrStatus::NumericalFailure};
   y.push_back(1/v);jac-=2*std::log(v);
 }
 // Do not certify artificial ties created by reciprocal rounding.
 std::vector<std::size_t> order;
 for(std::size_t i=0;i<x.size();++i)order.push_back(i);
 std::sort(order.begin(),order.end(),[&](std::size_t i,std::size_t j){return x[i]<x[j];});
 for(std::size_t i=1;i<order.size();++i)
   if(x[order[i]]!=x[order[i-1]]&&y[order[i]]==y[order[i-1]])
     return {NAN,NAN,s,NAN,0,InvBurrStatus::NumericalFailure};
 if(!std::isnan(s)&&(!(s>0)||!std::isfinite(s)))return {NAN,NAN,s,NAN,0,InvBurrStatus::InvalidInit};
 if(!std::isnan(s)&&(!(1/s>0)||!std::isfinite(1/s)))return {NAN,NAN,s,NAN,0,InvBurrStatus::NumericalFailure};
 if(!std::isnan(s)&&std::isnan(a)&&std::isnan(b))
   for(std::size_t i=0;i<x.size();++i)
     if(x[i]!=s&&y[i]==1/s)return {NAN,NAN,s,NAN,0,InvBurrStatus::NumericalFailure};
 auto r=burr_mle_holds(span{y.data(),y.size()},a,b,std::isnan(s)?s:1/s,tol,maxit);
 InvBurrStatus st=InvBurrStatus::Ok;
 if(r.status==BurrStatus::InvalidInit)st=InvBurrStatus::InvalidInit;
 if(r.status==BurrStatus::IterationFailure)st=InvBurrStatus::IterationFailure;
 if(r.status==BurrStatus::CertificateTie)st=InvBurrStatus::CertificateTie;
 if(r.status==BurrStatus::CertificateBudget)st=InvBurrStatus::CertificateBudget;
 if(r.status==BurrStatus::NumericalFailure)st=InvBurrStatus::NumericalFailure;
 if(r.status==BurrStatus::Unbounded)st=InvBurrStatus::Unbounded;
 if(r.status==BurrStatus::WeibullBoundary)st=InvBurrStatus::InvWeibullBoundary;
 if(r.status==BurrStatus::ParetoBoundary)st=InvBurrStatus::PowerBoundary;
 if(r.status==BurrStatus::AllGeOne)st=InvBurrStatus::AllLeOne;
 InvBurrResult out{r.shape1,r.shape2,std::isnan(s)?1/r.scale:s,r.logLik+jac,r.iterations,st};
 // The held-power Lomax cover excludes finite competitors on the rounded
 // transformed sample. Its bounds do not enclose the original observations.
 out.certified=r.certified && st!=InvBurrStatus::InvWeibullBoundary;
 out.singleton_proved=r.singleton_proved && !scale_only;
 out.stop_detail=invburr_stop_detail(r.stop_detail,jac,std::isnan(s)?NAN:s);
 // A solve on rounded reciprocals is only a proposal when the signed
 // bracket on the original data did not meet the requested accuracy.
 if(scale_only) {out.certified=false;out.singleton_proved=false;}
 // Reciprocal rounding is amplified by a held power. Check the fit on the
 // original data once that error is not small against the tolerance.
 if(!std::isnan(b)&&b*std::numeric_limits<double>::epsilon()>tol/64)out.certified=false;
 if(out.status==InvBurrStatus::Ok&&!out.certified&&!burr_local_accuracy(x,out.shape1,out.shape2,out.scale,{{std::isnan(a),std::isnan(b),std::isnan(s)}},tol,maxit,true,0,out.stop_detail)){out.status=InvBurrStatus::NumericalFailure;record_accuracy(out,tol,{out.shape1,out.shape2,out.scale},{std::isnan(a)?out.shape1:0,std::isnan(b)?out.shape2:0,std::isnan(s)?out.scale:0});}
 if(out.status==InvBurrStatus::Ok&&!out.certified){out.logLik=burr_local_loglik(x,out.shape1,out.shape2,out.scale,true);if(!std::isfinite(out.logLik))out.status=InvBurrStatus::NumericalFailure;}
 if(!std::isnan(s))for(auto& candidate:out.stop_detail.candidates)
   if(candidate.model==StopModel::None&&candidate.coef.size()==3)candidate.coef[2]=s;
 if(st==InvBurrStatus::InvWeibullBoundary && r.stop_detail.limit_coef.size()==2)
   out.stop_detail.limit_coef={r.stop_detail.limit_coef[0],1/r.stop_detail.limit_coef[1]};
 if((st==InvBurrStatus::PowerBoundary||st==InvBurrStatus::AllLeOne) && r.stop_detail.limit_coef.size()==2)
   out.stop_detail.limit_coef={std::isnan(s)?1/r.stop_detail.limit_coef[1]:s,r.stop_detail.limit_coef[0]};
 return out;
}


inline bool family_point(const InvBurrResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 3 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]) && c.coef[0] > 0 && c.coef[1] > 0 && c.coef[2] > 0;
}
// CertificateTie transports the reciprocal Burr certificate's witnesses, with
// likelihood bounds; an accurate converged search is already an uncertified Ok.
inline bool accurate_point(const InvBurrResult&, const FitCandidate&) { return false; }

inline FitOutcome outcome(const InvBurrResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  switch (r.status) {
    case InvBurrStatus::Ok: return r.singleton_proved ? FitOutcome::singleton(r.certified) : FitOutcome::unknown_cardinality(r.certified);
    case InvBurrStatus::InvWeibullBoundary: return FitOutcome::limit(r.certified);
    case InvBurrStatus::PowerBoundary: return FitOutcome::limit(true);
    case InvBurrStatus::InvalidInit: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case InvBurrStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::Unresolved);
    case InvBurrStatus::AllLeOne: return FitOutcome::limit(true);
    case InvBurrStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case InvBurrStatus::CertificateTie: return comparison_outcome_of(r);
    case InvBurrStatus::CertificateBudget: return FitOutcome::budget();
    case InvBurrStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}


}
