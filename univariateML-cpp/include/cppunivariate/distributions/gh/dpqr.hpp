// X = mu + beta*W + sqrt(W)*Z with Z standard normal and
// W ~ GIG(lambda, delta^2, alpha^2-beta^2). Work in log W.
#pragma once
#include "../../core/libm.hpp"
#include "../gig/kernel.hpp"
#include "../hyperbolic/dpqr.hpp"

namespace cppunivariate { namespace gh_detail {

typedef ExtendedReal Real;
constexpr Real half_log_tau = CPPUNIV_EXTENDED_LITERAL(.91893853320467274,.918938533204672741780329736L);

inline bool valid(double lambda,double alpha,double beta,double delta,double mu) {
  return std::isfinite(lambda) && std::isfinite(mu) && std::isfinite(alpha)
      && alpha>std::abs(beta) && std::isfinite(delta) && delta>0;
}

inline Real log_gamma(Real alpha,Real beta) {
  return (std::log(alpha-std::abs(beta))+std::log(alpha)+std::log1p(std::abs(beta)/alpha))/2;
}

inline gig_detail::Kernel mixing(Real lambda,Real log_delta,Real log_rate) {
  return gig_detail::Kernel(lambda,2*log_delta-gig_detail::log2_value,
                            2*log_rate-gig_detail::log2_value);
}

struct Law {
  Real lambda, alpha, log_alpha, beta, delta;
  gig_detail::Kernel prior;
  Real normalizer;
  Law(Real l,Real a,Real b,Real d)
    : lambda(l),alpha(a),log_alpha(std::log(a)),beta(b),delta(d),
      prior(mixing(l,std::log(d),log_gamma(a,b))),normalizer(d==0 && l<16 ?
          std::exp(libm::lgamma(1+l)+l*(1-std::log(l)))/l : prior.normalizer()) {}

  gig_detail::Kernel tilted(Real y,Real order) const {
    return mixing(order,std::log(std::hypot(delta,y)),log_alpha);
  }

  // At W0, the mode of the mixing law in log variance, the
  // conditional normal residual can be small even if the drift is
  // many billions of standard deviations. Form W0 from the original
  // coefficients, keeping the product and subtraction residuals.
  Real residual(Real y,Real low) const {
    const Real sd=std::exp(prior.mode/2), drift=beta*sd;
    const Real naive=y/sd-drift;
    if (std::abs(drift)<100 || std::abs(naive)>.5*std::abs(drift)) return naive;
    namespace tw=special::three_word;
    // Factor out powers of two before squaring. In particular
    // gamma^2*delta^2 can overflow even at an ordinary W0.
    int ea,ed,el,eb;
    const tw::Number a{std::frexp(double(alpha),&ea)}, b{std::ldexp(double(beta),-ea)};
    const tw::Number d{std::frexp(double(delta),&ed)}, tilt{std::frexp(double(beta),&eb)};
    std::frexp(double(lambda),&el);
    const bool no_product=delta==0 || std::abs(beta)==alpha;
    const int eh=no_product ? el : lambda==0 ? ea+ed : std::max(el,ea+ed);
    const tw::Number l{std::ldexp(double(lambda),-eh)};
    const tw::Number scale{no_product ? 0. : std::ldexp(d.high,ea+ed-eh)};
    const auto g2=tw::multiply(tw::add(a,tw::negative(b)),tw::add(a,b));
    const auto h=tw::root(tw::add(tw::multiply(l,l),tw::multiply(g2,tw::multiply(scale,scale))));
    const auto w=lambda>=0 ? tw::divide(tw::add(h,l),g2)
                           : tw::divide(tw::multiply(d,d),tw::add(h,tw::negative(l)));
    const int exponent=eb+(lambda>=0 ? eh-2*ea : 2*ed-eh);
    const auto product=tw::multiply(tilt,w);
    const tw::Number center{std::ldexp(product.high,exponent),std::ldexp(product.low,exponent),
                            std::ldexp(product.tiny,exponent)};
    const double hi=y;
    if (!std::isnormal(center.high) || !std::isfinite(hi)) return naive;
    const auto diff=tw::add(tw::Number{hi,double(y-hi+low)},tw::negative(center));
    return diff.high/sd;
  }

  // Relative log mode of the tilted kernel. The hyperbolic tangent
  // half-angle identity avoids subtracting two large log modes.
  Real shift(const gig_detail::Kernel& k,Real y,Real residual,Real change) const {
    const Real raw=k.mode-prior.mode;
    if (std::abs(raw)>.5) return raw;
    const Real sd=std::exp(prior.mode/2), b=beta*sd, v=y/sd;
    const Real p=std::exp(prior.log_p)+b*b/2;
    const Real q=std::exp(prior.log_q)+v*v/2;
    const Real h=std::hypot(lambda-change,2*std::sqrt(p)*std::sqrt(q));
    if (!(p+q+h>0 && std::isfinite(p+q+h))) return raw;
    return 2*std::atanh((residual*(v+b)/2-change)/(p+q+h));
  }

  // Posterior peak relative to the mixing peak.
  Real log_density(Real y,Real low=0) const {
    // For the variance-gamma face the inverse rate vanishes at
    // the location. The posterior integral is then a gamma integral.
    if (delta==0 && y==0) {
      if (lambda<=.5) return INFINITY;
      const Real u=std::abs(beta)/alpha;
      const Real penalty=u<.5 ? std::log1p(-u*u) :
          std::log((alpha-std::abs(beta))/alpha)+std::log1p(u);
      return log_alpha-gig_detail::log2_value/2-half_log_tau
          +special::log_gamma_ratio(lambda,-.5,0)+lambda*penalty;
    }
    const auto post=tilted(y,lambda-.5);
    const Real r=residual(y,low);
    const Real t=shift(post,y,r,.5);
    const Real sd=std::exp(post.mode/2);
    const Real z=std::abs(t)<.5 ? r*std::exp(-t/2)-2*beta*std::exp(prior.mode/2)*std::sinh(t/2)
                                : y/sd-beta*sd;
    return std::log(post.normalizer()/normalizer)-half_log_tau-post.mode/2
        -prior.loss(t)-(z/2)*z;
  }
};

// Tail in direction sign. Write z=(y-b*W)/sqrt(W) in reflected coordinates.
// For z >= 0 absorb exp(-z^2/2) into a second GIG law. Its integral
// against the normal Mills ratio stays usable below probability underflow.
// For z < 0 integrate the ordinary normal probability under the prior.
struct Tail {
  Real y,b,edge,base,offset;
  int direction;
  bool split;
  Tail(const Law& law,Real x,int sign,Real r) : y(sign*x),b(sign*law.beta),
      edge(0),base(law.prior.mode),offset(r),direction(sign),
      split((y>0 && b>0) || (y<0 && b<0)) {
    if (split) {
      const Real relative=sign*r/(b*std::exp(base/2));
      edge=std::abs(relative)<.5 ? std::log1p(relative)
                                 : std::log(std::abs(y))-std::log(std::abs(b))-base;
    }
  }

  Real z_at(Real t) const {
    if (split && std::abs(t-edge)<1) {
      const Real root=std::sqrt(std::abs(y))*std::sqrt(std::abs(b));
      return (b>0 ? -2 : 2)*root*std::sinh((t-edge)/2);
    }
    const Real sd=std::exp((base+t)/2);
    return y/sd-b*sd;
  }

  Real part(const Law& law,bool small) const {
    if (!split && small!=(y>0 || (y==0 && b<=0))) return -INFINITY;
    const auto k=small ? law.tilted(y,law.lambda) : law.prior;
    const bool below=(b>0)==small;
    const Real lo=split && !below ? edge : -INFINITY;
    const Real hi=split && below ? edge : INFINITY;
    const Real mode=small ? law.shift(k,direction*y,offset,0) : 0;
    const Real peak=std::clamp(mode,lo,hi);
    const Real z=small ? z_at(peak) : 0;
    const Real height=-law.prior.loss(peak)-(z/2)*z;
    if (std::isinf(height)) return -INFINITY;
    Real area=0;
    for (int dir : {-1,1}) {
      const Real extent=dir<0 ? peak-lo : hi-peak;
      if (extent<=0) continue;
      const auto side=k.side(dir<0).beyond(std::abs(peak-mode));
      const auto integrand=[&](double u) {
        const Real arg=z_at(peak+dir*Real(u));
        const Real factor=small ? special::normal_log_mills(std::max(Real(0),arg))-half_log_tau
                               : special::normal_log_upper(std::min(Real(0),arg));
        return double(std::exp(factor-side.drop(u)));
      };
      Real pos=0, step=std::min(Real(.5),side.width()/2);
      // Resolve a sharp transition at the conditional normal median.
      const Real transition=split ? 1/(std::sqrt(std::abs(y))*std::sqrt(std::abs(b))) : INFINITY;
      for (int i=0; i<8192 && pos<extent && step>0; ++i) {
        const Real distance=std::abs((edge-peak)-dir*pos);
        if (split) step=std::min(step,std::max(transition,distance/2));
        const Real end=std::min(extent,pos+step);
        if (end==pos) break;
        area+=distributions::nig_detail::panel(integrand,pos,end);
        pos=end;
        if (side.drop(pos)>55+pos/2) break;
        step=std::min(Real(.5),step*2);
      }
    }
    return height+std::log(area/law.normalizer);
  }

  Real log_probability(const Law& law) const {
    const Real a=part(law,true), c=part(law,false);
    if (a==-INFINITY) return c;
    if (c==-INFINITY) return a;
    return std::max(a,c)+std::log1p(std::exp(-std::abs(a-c)));
  }
};

inline special::LogTails tails(const Law& law,Real y,Real low=0) {
  if (y==0 && law.beta==0) return special::tails_from_log(-gig_detail::log2_value,true);
  const Real r=law.residual(y,low);
  int sign=r<0 ? -1 : 1;
  Real lp=Tail(law,y,sign,r).log_probability(law);
  if (lp>-.25) {
    sign=-sign;
    lp=Tail(law,y,sign,r).log_probability(law);
  }
  return special::tails_from_log(lp,sign<0);
}

} // namespace gh_detail
namespace distributions {

inline double dgh(double x,double lambda,double alpha,double beta,double delta,double mu,bool log) {
  if (!gh_detail::valid(lambda,alpha,beta,delta,mu) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x)) return log ? special::kNegInf : 0;
  if (lambda==1) return dhyperbolic(x,alpha,beta,delta,mu,log);
  if (lambda==-.5) return dnig(x,alpha,beta,delta,mu,log);
  const gh_detail::Law law(lambda,alpha,beta,delta);
  const double y=x-mu;
  const auto value=std::isfinite(y) ? law.log_density(y,special::addition_residual(x,-mu,y))
                                    : law.log_density(ExtendedReal(x)-mu);
  return log ? value : std::exp(value);
}

inline double pgh(double q,double lambda,double alpha,double beta,double delta,double mu,
                  bool lower_tail,bool log_p) {
  if (!gh_detail::valid(lambda,alpha,beta,delta,mu) || std::isnan(q)) return special::kNaN;
  if (!std::isfinite(q))
    return special::tail_probability(special::tails_from_log(special::kNegInf,q<0),lower_tail,log_p);
  if (lambda==1) return phyperbolic(q,alpha,beta,delta,mu,lower_tail,log_p);
  if (lambda==-.5) return pnig(q,alpha,beta,delta,mu,lower_tail,log_p);
  const gh_detail::Law law(lambda,alpha,beta,delta);
  const double y=q-mu;
  const auto pair=std::isfinite(y) ? gh_detail::tails(law,y,special::addition_residual(q,-mu,y))
                                   : gh_detail::tails(law,ExtendedReal(q)-mu);
  return special::tail_probability(pair,lower_tail,log_p);
}

inline double qgh(double p,double lambda,double alpha,double beta,double delta,double mu,
                  bool lower_tail,bool log_p) {
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!gh_detail::valid(lambda,alpha,beta,delta,mu) || !t.valid) return special::kNaN;
  if (std::isinf(t.lower)) return special::kNegInf;
  if (std::isinf(t.upper)) return special::kPosInf;
  if (lambda==1) return qhyperbolic(p,alpha,beta,delta,mu,lower_tail,log_p);
  if (lambda==-.5) return qnig(p,alpha,beta,delta,mu,lower_tail,log_p);
  const gh_detail::Law law(lambda,alpha,beta,delta);
  if (beta==0 && std::abs(t.lower-t.upper)<.001) {
    // Integrate the signed mass from the center, preserving the
    // low word of a log probability close to log(1/2).
    const double offset=special::probability_offset(p,log_p)*(lower_tail ? 1 : -1);
    if (offset==0) return mu;
    ExtendedReal d=std::abs(offset)*std::exp(-law.log_density(0));
    for (int i=0;i<24;++i) {
      ExtendedReal integral=0;
      for (bool left:{false,true}) {
        auto add=[&](ExtendedReal u,ExtendedReal w) {
          const ExtendedReal sd=std::exp((law.prior.mode+(left ? -u : u))/2);
          integral+=w*std::erf(d/(std::sqrt(ExtendedReal(2))*sd))/2;
        };
        law.prior.side(left).visit(add,1);
      }
      const ExtendedReal step=(std::abs(offset)-integral/law.normalizer)*std::exp(-law.log_density(d));
      if (std::abs(step)<=1e-14*d) return mu+std::copysign(d,offset);
      d+=step;
      if (!(d>0 && std::isfinite(d))) break;
    }
  }
  const bool left=t.lower<t.upper;
  const ExtendedReal target=left ? t.lower : t.upper;
  const auto error=[&](ExtendedReal y) {
    const auto pair=gh_detail::tails(law,y);
    return (left ? pair.lower : pair.upper)-target;
  };
  const auto origin=error(0);
  if (origin==0) return mu;
  const int dir=(origin>0)==left ? -1 : 1;
  const ExtendedReal sd=std::exp(law.prior.mode/2);
  ExtendedReal lo=0, hi=std::max(sd,std::abs(beta*sd)*sd);
  if (!(hi>0 && std::isfinite(hi))) return special::kNaN;
  const int sense=origin>0 ? 1 : -1;
  // A broad mixing density can put the initial scale hundreds of
  // powers of two away from the root. Expand by whole blocks, then
  // work in asinh(distance/delta) inside the sign bracket.
  const bool broad=law.normalizer>32;
  for (int i=0; i<2048 && sense*error(dir*hi)>0; ++i) {
    lo=hi;
    const bool block=broad && hi<std::ldexp(std::numeric_limits<ExtendedReal>::max(),-32);
    hi=std::ldexp(hi,block ? 32 : 1);
    if (!std::isfinite(hi)) return dir*special::kPosInf;
  }
  const bool transformed=broad && hi/delta<std::numeric_limits<ExtendedReal>::max()/2
                               && hi<std::numeric_limits<ExtendedReal>::max()/2;
  if (transformed) {
    lo=std::asinh(lo/delta);
    hi=std::asinh(hi/delta);
  }
  ExtendedReal u=lo+(hi-lo)/2;
  for (int i=0; i<2048; ++i) {
    const ExtendedReal d=transformed ? delta*std::sinh(u) : u;
    const ExtendedReal err=error(dir*d);
    if (std::isnan(err)) return special::kNaN;
    if (err==0 || u==lo || u==hi) return mu+dir*d;
    if (sense*err>0) lo=u;
    else hi=u;
    // At extreme log probabilities even the difference between log
    // density and log tail loses the entire Newton correction.
    if (!transformed && hi-lo<2e-14*std::abs(mu+dir*d)) return mu+dir*d;
    if (target+err < -1e8 || target < -1e8) {
      u=lo+(hi-lo)/2;
      continue;
    }
    const auto step=sense*err*std::exp(target+err-law.log_density(dir*d));
    if (step!=0 && std::abs(step)<2e-14*std::abs(mu+dir*d)) return mu+dir*d;
    const auto next=u+(transformed ? step/std::hypot(ExtendedReal(delta),d) : step);
    u=next>lo && next<hi ? next : lo+(hi-lo)/2;
  }
  return special::kNaN;
}

template<typename Rng>
inline double rgh(Rng& rng,double lambda,double alpha,double beta,double delta,double mu) {
  if (!gh_detail::valid(lambda,alpha,beta,delta,mu)) return special::kNaN;
  const auto k=gh_detail::mixing(lambda,std::log(ExtendedReal(delta)),gh_detail::log_gamma(alpha,beta));
  const auto sd=std::exp((k.mode+gig_detail::sample_offset(rng,k))/2);
  return mu+sd*(rng.rnorm()+beta*sd);
}

} } // namespace cppunivariate::distributions
