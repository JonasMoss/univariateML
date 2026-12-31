#pragma once
#include <cppunivariate/distributions/fkml/dpqr.hpp>

namespace cppunivariate {
namespace fkml {
namespace fit_detail {

// Proposal scores only. Re-evaluate the selected point with dfkml.
// Newton steps in -log(u) on the smaller tail. Residuals measured
// from the support edge keep their scale when the endpoint is close.
inline double trial_log_density(double x, double mu, double sigma, double a, double b) {
  const auto fallback = [=]() { return distributions::dfkml(x,mu,sigma,a,b,true); };
  double z=(x-mu)/sigma;
  if (!std::isfinite(z) || std::abs(z)>1e7) return fallback();
  const auto box=[](double t,double lp) { return std::abs(t*lp)<1e-30 ? lp : std::expm1(t*lp)/t; };
  const double half=std::log(2.);
  if (z>box(a,-half)-box(b,-half)) {
    z=-z;
    std::swap(a,b);
  }
  const double gap=1+a*z;
  const bool edge=a>0 && gap<.25;
  if (edge && gap<1e-4) return fallback();
  double t=edge ? -std::log(gap)/a : half;
  if (a<0 && z<0) t=std::log1p(a*z)/(-a);
  t=std::max(t,half);
  for (int k=0;k<14 && t<100;++k) {
    const double u=std::exp(-t), lv=std::log1p(-u);
    const double first=std::exp(-a*t), second=u*std::exp((b-1)*lv);
    const double residual=edge ? (first-gap)/a-box(b,lv) : box(a,-t)-box(b,lv)-z;
    const double step=residual/(first+second);
    if (std::abs(step)<2e-15*(1+t))
      return -std::log(sigma)-t-std::log(first+second);
    t=std::max(half,t+step);
  }
  return fallback();
}
}
}
}
