// X = mu + beta*W + sqrt(W)*Z with Z standard normal and
// W ~ GIG(lambda, delta^2, alpha^2-beta^2). Work in log W.
#pragma once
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
  Real lambda, log_alpha, beta, delta;
  gig_detail::Kernel prior;
  Real normalizer;
  Law(Real l,Real a,Real b,Real d)
    : lambda(l),log_alpha(std::log(a)),beta(b),delta(d),
      prior(mixing(l,std::log(d),log_gamma(a,b))),normalizer(prior.normalizer()) {}

  gig_detail::Kernel tilted(Real y,Real order) const {
    return mixing(order,std::log(std::hypot(delta,y)),log_alpha);
  }

  // Posterior peak relative to the mixing peak. Evaluating the normal
  // exponent here avoids subtracting large Bessel log normalizers.
  Real log_density(Real y) const {
    const auto post=tilted(y,lambda-.5);
    const Real sd=std::exp(post.mode/2), z=y/sd-beta*sd;
    return std::log(post.normalizer()/normalizer)-half_log_tau-post.mode/2
        -prior.loss(post.mode-prior.mode)-(z/2)*z;
  }
};

// Tail in direction sign. Write z=(y-b*W)/sqrt(W) in reflected coordinates.
// For z >= 0 absorb exp(-z^2/2) into a second GIG law. Its integral
// against the normal Mills ratio stays usable below probability underflow.
// For z < 0 integrate the ordinary normal probability under the prior.
struct Tail {
  Real y,b,edge;
  bool split;
  Tail(const Law& law,Real x,int sign) : y(sign*x),b(sign*law.beta),
      edge(std::log(std::abs(y))-std::log(std::abs(b))),
      split((y>0 && b>0) || (y<0 && b<0)) {}

  Real z_at(Real t) const {
    if (split && std::abs(t-edge)<1) {
      const Real root=std::sqrt(std::abs(y))*std::sqrt(std::abs(b));
      return (b>0 ? -2 : 2)*root*std::sinh((t-edge)/2);
    }
    const Real sd=std::exp(t/2);
    return y/sd-b*sd;
  }

  Real part(const Law& law,bool small) const {
    if (!split && small!=(y>0 || (y==0 && b<=0))) return -INFINITY;
    const auto k=small ? law.tilted(y,law.lambda) : law.prior;
    const bool below=(b>0)==small;
    const Real lo=split && !below ? edge : -INFINITY;
    const Real hi=split && below ? edge : INFINITY;
    const Real peak=std::clamp(k.mode,lo,hi);
    const Real z=small ? z_at(peak) : 0;
    const Real height=-law.prior.loss(peak-law.prior.mode)-(z/2)*z;
    if (std::isinf(height)) return -INFINITY;
    Real area=0;
    for (int dir : {-1,1}) {
      const Real extent=dir<0 ? peak-lo : hi-peak;
      if (extent<=0) continue;
      const auto side=k.side(dir<0).beyond(std::abs(peak-k.mode));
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

inline special::LogTails tails(const Law& law,Real y) {
  if (y==0 && law.beta==0) return special::tails_from_log(-gig_detail::log2_value,true);
  int sign=y<law.beta*std::exp(law.prior.mode) ? -1 : 1;
  Real lp=Tail(law,y,sign).log_probability(law);
  if (lp>-.25) {
    sign=-sign;
    lp=Tail(law,y,sign).log_probability(law);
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
  const auto value=law.log_density(ExtendedReal(x)-mu);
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
  return special::tail_probability(gh_detail::tails(law,ExtendedReal(q)-mu),lower_tail,log_p);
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
  for (int i=0; i<2048 && sense*error(dir*hi)>0; ++i) {
    lo=hi;
    hi*=2;
    if (!std::isfinite(hi)) return dir*special::kPosInf;
  }
  ExtendedReal d=(lo+hi)/2;
  for (int i=0; i<2048; ++i) {
    const ExtendedReal err=error(dir*d);
    if (std::isnan(err)) return special::kNaN;
    if (err==0 || d==lo || d==hi) return mu+dir*d;
    if (sense*err>0) lo=d;
    else hi=d;
    const auto step=sense*err*std::exp(target+err-law.log_density(dir*d));
    if (std::abs(step)<2e-14*std::abs(mu+dir*d)) return mu+dir*d;
    d=d+step>lo && d+step<hi ? d+step : lo+(hi-lo)/2;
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
