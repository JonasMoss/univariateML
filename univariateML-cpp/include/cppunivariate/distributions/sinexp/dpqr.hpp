#pragma once
#include "../../core/libm.hpp"
#include "phase.hpp"
#include "../exp/dpqr.hpp"
#include "../../core/constants.hpp"

namespace cppunivariate { namespace sinexp_detail {
constexpr double log2=.69314718055994530942;
inline bool valid(double freq) {return freq>=0 && std::isfinite(freq);}
inline double sine(double x) {return std::sin(pi*std::remainder(x,2.));}

// Integrate over the shorter of [0,v] and [v,1], v=exp(-x).
// The mean density there is 1 + sign * sin(pi*(freq-w))*sinc(pi*w)
// with w=freq*length. At a trough split this into two positive terms.
inline special::LogTails tails(double x,double freq) {
  const bool lower=x<log2;
  const double length=lower ? -std::expm1(-x) : libm::exp(-x);
  const double log_length=lower ? std::log(length) : -x;
  const double logw=std::log(freq)+log_length;
  const double f=std::remainder(freq,2.);
  const double offset=std::remainder(f+(lower ? .5 : -.5),2.);
  double correction=0;
  if (logw < -40 && offset==0) {
    // Both endpoints of the integration interval approach the same zero.
    correction=std::log(2*pi*pi/3)+2*logw;
  } else if (logw<36) {
    const double w=length>=std::numeric_limits<double>::min() ?
        freq*length : libm::exp(logw);
    const double t=pi*w;
    if (w<.25) {
      const double a=t*t;
      const double deficit=t<.1 ?
          a*(1./6-a*(1./120-a*(1./5040-a*(1./362880-a/39916800)))) :
          1-std::sin(t)/t;
      const double half=sine((offset-w)*.5);
      correction=std::log(deficit+2*half*half*(1-deficit));
    } else {
      const double r=std::remainder(w,2.);
      correction=std::log1p((lower ? 1 : -1)*sine(f-r)*sine(r)/t);
    }
  }
  return special::tails_from_log(log_length+correction,lower);
}
} // namespace sinexp_detail
namespace distributions {
inline double dsinexp(double x,double freq,bool log) {
  if (!sinexp_detail::valid(freq) || std::isnan(x)) return special::kNaN;
  if (x<0 || std::isinf(x)) return log ? special::kNegInf : 0;
  if (freq==0) return dexp(x,1,log);
  const double f=std::remainder(freq,2.);
  double ls;
  if ((f==-.5 && x<1e-100) || (f==.5 && x>80)) {
    ls=std::log(pi*freq)+(x<1 ? std::log(x) : -x);
  } else {
    const double phase=sinexp_detail::distance(x,freq);
    ls=std::log(std::abs(sinexp_detail::sine(phase)));
  }
  const double ld=sinexp_detail::log2-x+2*ls;
  return log ? ld : libm::exp(ld);
}

inline double psinexp(double q,double freq,bool lower_tail,bool log_p) {
  if (!sinexp_detail::valid(freq) || std::isnan(q)) return special::kNaN;
  if (q<=0 || std::isinf(q) || freq==0) return pexp(q,1,lower_tail,log_p);
  return special::tail_probability(sinexp_detail::tails(q,freq),lower_tail,log_p);
}

inline double qsinexp(double p,double freq,bool lower_tail,bool log_p) {
  if (!sinexp_detail::valid(freq)) return special::kNaN;
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid) return special::kNaN;
  if (freq==0 || std::isinf(t.lower) || std::isinf(t.upper))
    return qexp(p,1,lower_tail,log_p);
  // Integrating a density bounded by 2 gives S(x)<=2*exp(-x).
  // For tiny lower probabilities bisect in log(x), including cubic tails.
  const bool lower=t.lower<t.upper;
  if (t.lower < -740) {
    // Below the halfway point of the smallest binary64 interval
    // the inverse rounds to zero. At an endpoint zero F is cubic.
    const double m=-1075*sinexp_detail::log2;
    const double offset=std::remainder(freq,2.)+.5;
    const double cutoff=offset==0 ? 3*m+std::log(2*pi*pi/3)+2*std::log(freq) :
      m+sinexp_detail::log2+2*std::log(std::abs(sinexp_detail::sine(offset*.5)));
    if (t.lower<=cutoff) return 0;
  }
  if (t.upper < -3000) {
    const double offset=std::remainder(freq,2.)-.5;
    if (offset==0) return (-t.upper+std::log(2*pi*pi/3)+2*std::log(freq))/3;
    return -t.upper+sinexp_detail::log2+2*std::log(std::abs(sinexp_detail::sine(offset*.5)));
  }
  double a=lower ? -748 : 0,b=lower ? 1 : 1-t.upper;
  for (int i=0;i<86;++i) {
    const double mid=(a+b)*.5;
    if (mid==a || mid==b) break;
    const double x=lower ? libm::exp(mid) : mid;
    if (x==0) {a=mid; continue;}
    const auto l=sinexp_detail::tails(x,freq);
    if (lower ? l.lower<t.lower : l.upper>t.upper) a=mid;
    else b=mid;
  }
  return lower ? libm::exp(b) : b;
}

template<typename Rng>
inline double rsinexp(Rng& rng,double freq) {
  if (!sinexp_detail::valid(freq)) return special::kNaN;
  if (freq==0) return rexp(rng,1);
  for (;;) {
    const double v=rng.runif(0.,1.);
    if (!(v>0 && v<1)) continue;
    const auto y=special::two_word::multiply(special::two_word::sum(v,-.5),{freq,0});
    const double angle=std::remainder(y.high,1.)+std::remainder(y.low,1.);
    if (2*rng.runif(0.,1.) < 1+std::sin(2*pi*angle)) return -std::log(v);
  }
}
} } // namespace cppunivariate::distributions
