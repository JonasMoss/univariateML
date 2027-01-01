// Variance-gamma is the delta=0 face of the GH normal mixture.
// In the alternative gamma difference, the rates are alpha +/- beta.
#pragma once
#include "../../core/libm.hpp"
#include "../gh/dpqr.hpp"
#include "../beta/dpqr.hpp"

namespace cppunivariate { namespace vg_detail {

typedef ExtendedReal Real;

inline bool valid(double l,double a,double b,double m) {
  return l>0 && gh_detail::valid(l,a,b,1,m);
}

inline special::LogTails tails(const gh_detail::Law& law,Real y,Real low=0) {
  if (y==0) {
    // U/(U+V) is beta for iid unit-rate gammas. Form the smaller
    // argument directly even when the tilt almost equals the rate.
    const Real q=((law.alpha-std::abs(law.beta))/law.alpha)/2;
    const double lp=distributions::pbeta(q,law.lambda,law.lambda,true,true);
    return special::tails_from_log(lp,law.beta>=0);
  }
  // For small shape the gamma law on log W has a long left tail.
  // In the outward direction the normal factor cuts off that tail.
  if (law.lambda<.125) {
    const int sign=y<0 ? -1 : 1;
    const Real lp=gh_detail::Tail(law,y,sign,law.residual(y,low)).log_probability(law);
    return special::tails_from_log(lp,sign<0);
  }
  return gh_detail::tails(law,y,low);
}

// In a symmetric law the probability from zero to d can be much
// smaller than an ulp of 1/2. Below W=d^2/100 the normal half-mass
// differs from 1/2 by less than 8e-24, even at a singular location.
inline Real central(const gh_detail::Law& law,Real d) {
  if (law.lambda>=16) {
    Real total=0;
    for (bool left:{false,true}) {
      auto add=[&](Real u,Real weight) {
        const Real sd=libm::exp((law.prior.mode+(left ? -u : u))/2);
        total+=weight*std::erf(d/(std::sqrt(Real(2))*sd))/2;
      };
      law.prior.side(left).visit(add,1);
    }
    return total/law.normalizer;
  }
  const Real cutoff=2*(std::log(d)+law.log_alpha)-std::log(Real(200));
  if (cutoff>5) return .5;
  const Real l=law.lambda, lng=libm::lgamma(l);
  Real total=libm::exp(special::gamma_log_tails(cutoff,l).lower)/2;
  const auto f=[&](double t) {
    const Real z=std::sqrt(Real(50))*libm::exp((cutoff-t)/2);
    return double(libm::exp(l*t-libm::exp(Real(t))-lng)*std::erf(z)/2);
  };
  for (Real t=cutoff;t<5;t+=1)
    total+=distributions::nig_detail::panel(f,t,std::min(t+1,Real(5)));
  return total;
}

} // namespace vg_detail
namespace distributions {

inline double dvg(double x,double lambda,double alpha,double beta,double mu,bool log) {
  if (!vg_detail::valid(lambda,alpha,beta,mu) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x)) return log ? special::kNegInf : 0;
  const gh_detail::Law law(lambda,alpha,beta,0);
  const double y=x-mu;
  const auto ld=std::isfinite(y) ? law.log_density(y,special::addition_residual(x,-mu,y))
                                 : law.log_density(ExtendedReal(x)-mu);
  return log ? ld : libm::exp(ld);
}

inline double pvg(double q,double lambda,double alpha,double beta,double mu,
                  bool lower_tail,bool log_p) {
  if (!vg_detail::valid(lambda,alpha,beta,mu) || std::isnan(q)) return special::kNaN;
  if (!std::isfinite(q))
    return special::tail_probability(special::tails_from_log(special::kNegInf,q<0),lower_tail,log_p);
  const gh_detail::Law law(lambda,alpha,beta,0);
  const double y=q-mu;
  const auto pair=std::isfinite(y) ? vg_detail::tails(law,y,special::addition_residual(q,-mu,y))
                                   : vg_detail::tails(law,ExtendedReal(q)-mu);
  return special::tail_probability(pair,lower_tail,log_p);
}

inline double qvg(double p,double lambda,double alpha,double beta,double mu,
                  bool lower_tail,bool log_p) {
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid || !vg_detail::valid(lambda,alpha,beta,mu)) return special::kNaN;
  if (std::isinf(t.lower)) return special::kNegInf;
  if (std::isinf(t.upper)) return special::kPosInf;
  const gh_detail::Law law(lambda,alpha,beta,0);
  const bool left=t.lower<t.upper;
  const ExtendedReal target=left ? t.lower : t.upper;
  const ExtendedReal offset=special::probability_offset(p,log_p)*(lower_tail ? 1 : -1);
  const bool central=beta==0 && std::abs(offset)<.001;
  const auto origin=vg_detail::tails(law,0);
  const ExtendedReal start=central ? -offset : (left ? origin.lower : origin.upper)-target;
  if (start==0) return mu;
  const int dir=central ? (offset<0 ? -1 : 1) : (start>0)==left ? -1 : 1;
  const int sense=start>0 ? 1 : -1;
  // Work in log distance. As lambda tends to zero, even a quartile
  // can be hundreds of orders of magnitude closer than a typical draw.
  ExtendedReal lo=-746, hi=711;
  if (lambda<.125) {
    // X-mu = G_r-G_s. Each outward tail is bounded by the
    // corresponding gamma tail. If the bound is already below the
    // requested tail at half an ulp, the quantile rounds to mu.
    const double gap=std::abs(std::nextafter(mu,dir*special::kPosInf)-mu);
    if (std::isfinite(gap)) {
      const double half=std::log(gap)-gig_detail::log2_value;
      const double rate=alpha-dir*beta;
      const double lr=std::isfinite(rate) ? std::log(rate)
                                          : std::log(alpha)+std::log1p(-dir*beta/alpha);
      const double bound=special::gamma_log_tails(half+lr,lambda).upper;
      const double requested=dir<0 ? t.lower : t.upper;
      if (bound<requested-1e-11*(1-requested)) return mu;
      lo=std::max(lo,ExtendedReal(half-1));
    }
  }
  ExtendedReal s=std::clamp(law.prior.mode/2,lo,hi);
  for (int i=0;i<180;++i) {
    const ExtendedReal d=libm::exp(s);
    ExtendedReal f;
    if (d==0) f=1;
    else if (!std::isfinite(d)) f=-1;
    else if (central) f=std::abs(offset)-vg_detail::central(law,d);
    else {
      const auto pair=vg_detail::tails(law,dir*d);
      f=sense*((left ? pair.lower : pair.upper)-target);
    }
    if (std::isnan(f)) return special::kNaN;
    if (f==0) return mu+dir*d;
    if (f>0) lo=s;
    else hi=s;
    const ExtendedReal mid=(lo+hi)/2;
    if (mid==lo || mid==hi || hi-lo<1e-14) return mu+dir*libm::exp(mid);
    ExtendedReal next=mid;
    if (d>0 && std::isfinite(d) && target > -1e8 && std::abs(f)<4) {
      const auto step=f*libm::exp((central ? 0 : target+sense*f)-law.log_density(dir*d)-s);
      if (step!=0 && std::abs(step)<1e-14) return mu+dir*d;
      if (s+step>lo && s+step<hi && s+step!=s && std::abs(step)<8) next=s+step;
    }
    s=next;
  }
  return special::kNaN;
}

template<typename Rng>
inline double rvg(Rng& rng,double lambda,double alpha,double beta,double mu) {
  if (!vg_detail::valid(lambda,alpha,beta,mu)) return special::kNaN;
  // Standardize before rescaling so neither squared rate is materialized.
  const ExtendedReal sd=libm::exp(std::log(ExtendedReal(rng.rgamma(lambda,1.)))/2
      +gig_detail::log2_value/2-gh_detail::log_gamma(alpha,beta));
  return mu+sd*(rng.rnorm()+beta*sd);
}

} } // namespace cppunivariate::distributions
