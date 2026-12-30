#pragma once
#include "lattice.hpp"
#include "../zeta/dpqr.hpp"

namespace cppunivariate {
namespace powbend_detail {
inline bool valid(double s, double omega) {
  return std::isfinite(s) && std::isfinite(omega) && (omega>0 || (omega==0 && s>1));
}
}
namespace distributions {
inline double dpowbend(double x, double s, double omega, bool log=false) {
  if (!powbend_detail::valid(s,omega) || std::isnan(x)) return special::kNaN;
  if (omega==0) return dzeta(x,s,log);
  if (x<1 || !std::isfinite(x) || x!=std::floor(x)) return log ? special::kNegInf : 0;
  const power_lattice::Law law{s,omega,0};
  const double lp=s==0 ? special::log1mexp(-omega)-omega*(x-1) :
    static_cast<double>(law.relative(x,law.peak(1,INFINITY))-power_lattice::normalizer(law,INFINITY));
  return log ? lp : std::exp(lp);
}
inline double ppowbend(double q, double s, double omega, bool lower_tail=true, bool log_p=false) {
  if (!powbend_detail::valid(s,omega) || std::isnan(q)) return special::kNaN;
  if (omega==0) return pzeta(q,s,lower_tail,log_p);
  if (s==0 && q>=1)
    return special::tail_probability(special::tails_from_log(-omega*std::floor(q),false),lower_tail,log_p);
  return power_lattice::cdf({s,omega,0},std::floor(q),INFINITY,lower_tail,log_p);
}
inline double powbend_quantile(double p, double s, double omega, bool lower, bool lg, bool fuzz) {
  if (!powbend_detail::valid(s,omega) || std::isnan(p) ||
      (lg ? p>0 : (p<0 || p>1))) return special::kNaN;
  if (omega==0) return zeta_quantile(p,s,lower,lg,fuzz);
  if (p==(lg ? special::kNegInf : 0)) return lower ? 1 : special::kPosInf;
  if (p==(lg ? 0 : 1)) return lower ? special::kPosInf : 1;
  const auto at=[&](double k) { return ppowbend(k,s,omega,lower,lg); };
  const double q=special::discrete_search(1,special::kPosInf,[&](double k) {
    return special::discrete_reached(at(k),p,lower,lg,fuzz);
  });
  return fuzz ? special::discrete_nearest(q,p,lower,lg,at) : q;
}
inline double qpowbend(double p, double s, double omega, bool lower_tail=true, bool log_p=false) {
  return powbend_quantile(p,s,omega,lower_tail,log_p,true);
}
template<typename Rng>
inline double rpowbend(Rng &rng, double s, double omega) {
  return powbend_quantile(rng.runif(0,1),s,omega,true,false,false);
}
}
}
