#pragma once
#include "../powbend/lattice.hpp"

namespace cppunivariate {
namespace zipfmand_detail {
inline bool valid(double N, double s, double v) {
  return N>=1 && N<=2147483647 && N==std::floor(N) &&
         std::isfinite(s) && std::isfinite(v) && v>-1;
}
}
namespace distributions {
inline double dzipfmand(double x, double N, double s, double v, bool log=false) {
  if (!zipfmand_detail::valid(N,s,v) || std::isnan(x)) return special::kNaN;
  if (x<1 || x>N || x!=std::floor(x)) return log ? special::kNegInf : 0;
  if (s==0) return log ? -std::log(N) : 1/N;
  const power_lattice::Law law{s,0,v};
  const double lp=static_cast<double>(law.relative(x,law.peak(1,N))-power_lattice::normalizer(law,N));
  return log ? lp : std::exp(lp);
}
inline double pzipfmand(double q, double N, double s, double v, bool lower_tail=true, bool log_p=false) {
  if (!zipfmand_detail::valid(N,s,v) || std::isnan(q)) return special::kNaN;
  return power_lattice::cdf({s,0,v},std::floor(q),N,lower_tail,log_p);
}
inline double zipfmand_quantile(double p, double N, double s, double v, bool lower, bool lg, bool fuzz) {
  if (!zipfmand_detail::valid(N,s,v) || std::isnan(p) ||
      (lg ? p>0 : (p<0 || p>1))) return special::kNaN;
  if (p==(lg ? special::kNegInf : 0)) return lower ? 1 : N;
  if (p==(lg ? 0 : 1)) return lower ? N : 1;
  return special::discrete_search(1,N,[&](double k) {
    return special::discrete_reached(pzipfmand(k,N,s,v,lower,lg),p,lower,lg,fuzz);
  });
}
inline double qzipfmand(double p, double N, double s, double v, bool lower_tail=true, bool log_p=false) {
  return zipfmand_quantile(p,N,s,v,lower_tail,log_p,true);
}
template<typename Rng>
inline double rzipfmand(Rng &rng, double N, double s, double v) {
  return zipfmand_quantile(rng.runif(0,1),N,s,v,true,false,false);
}
}
}
