// Symmetric q-Gaussian in signed inverse degrees of freedom eta.
// Scale is the ordinary Student scale on the heavy-tailed side.
#pragma once
#include "../../core/libm.hpp"
#include "../lst/dpqr.hpp"
#include "../norm/dpqr.hpp"
#include <cmath>

namespace cppunivariate {

// For nu = 1/|eta| the two gamma ratios, after division by the normal
// constant, are reciprocal by Gamma(1+nu/2) = (nu/2) Gamma(nu/2).
// The half-step correction uses its Stirling series for large nu.
inline double qgauss_log_mode(double eta) {
  if (!std::isfinite(eta)) return special::kNaN;
  if (eta == -1) return -std::log(2.0);
  constexpr double normal = -0.91893853320467274178;
  if (eta == 0) return normal;
  const double correction = special::log_half_gamma_correction(1/std::abs(eta));
  return normal + (eta > 0 ? correction : -correction);
}

namespace qgauss_detail {

inline bool valid(double mu, double sigma, double eta) {
  return std::isfinite(mu) && sigma > 0 && std::isfinite(sigma) && std::isfinite(eta);
}

// 1 + eta*z^2 near a bounded endpoint. Compare the two squares before
// dividing and retain subtraction and product residuals. Power-of-two
// scaling keeps both squares in range even at extreme scales.
inline double gap(double x, double mu, double sigma, double eta) {
  namespace cl = special::compensated_log;
  if (x == mu) return 1;
  if (eta == -1)
    return special::support_residual(x,mu,sigma,x < mu ? 1 : -1) *
           (1+std::abs(special::scaled_difference(x,mu,sigma)));
  const bool halve = !std::isfinite(x-mu);
  const auto d = halve ? cl::sum(.5*x,-.5*mu) : cl::sum(x,-mu);
  int ed = 0, es = 0;
  const double hi = std::frexp(d.high,&ed), s = std::frexp(sigma,&es);
  const cl::Number u{hi,std::scalbn(d.low,-ed)};
  const double a = std::scalbn(eta,2*(ed-es+int(halve)));
  if (a < -4) return -1;
  const auto ss = cl::multiply({s,0},{s,0});
  // If the rounded distance itself lands on the endpoint, normalizing
  // d.low by 2^ed can underflow. In that case expand the gap directly.
  if (d.low != 0 && cl::add(ss,cl::multiply({a,0},cl::multiply({hi,0},{hi,0}))).high == 0) {
    const double v = d.low/d.high;
    return -v*(2+v);
  }
  const auto delta = cl::add(ss,cl::multiply({a,0},cl::multiply(u,u)));
  return delta.high / ss.high;
}

inline double log_density(double x, double mu, double sigma, double eta) {
  if (std::isinf(x)) return special::kNegInf;
  const double z = special::scaled_difference(x,mu,sigma);
  const double v = (eta*z)*z;
  if (eta < 0 && v <= -.5) {
    const double w = gap(x,mu,sigma,eta);
    if (w < 0) return special::kNegInf;
    if (eta == -1) return -std::log(2.0)-std::log(sigma);
    if (w == 0) return eta < -1 ? special::kPosInf : special::kNegInf;
    const double penalty = eta < -1 ? (.5*(1+eta)/eta)*std::log(w)
                                    : (.5*(1+eta)*std::log(w))/eta;
    return qgauss_log_mode(eta)-std::log(sigma)-penalty;
  }
  // Near normality form log1p(v)/v, retaining the Gaussian penalty
  // even when eta*z^2 underflows or 1/eta overflows.
  double penalty;
  if (std::abs(v) < .5) {
    const double ratio = v == 0 ? 1 : std::log1p(v)/v;
    penalty = ((.5*(1+eta)*z)*ratio)*z;
  } else {
    const double lv = std::isfinite(v) ? std::log1p(v) :
        std::log(eta)+2*(special::log_abs_difference(x,mu)-std::log(sigma));
    penalty = eta < 1 ? (.5*(1+eta)*lv)/eta : (.5*(1+eta)/eta)*lv;
  }
  return qgauss_log_mode(eta)-std::log(sigma)-penalty;
}

} // namespace qgauss_detail

namespace distributions {

inline double dqgauss(double x, double mu, double sigma, double eta, bool log) {
  if (!qgauss_detail::valid(mu,sigma,eta) || std::isnan(x)) return special::kNaN;
  if (eta == 0) return dnorm(x,mu,sigma,log);
  const double ld = qgauss_detail::log_density(x,mu,sigma,eta);
  return log ? ld : std::exp(ld);
}

inline double pqgauss(double q, double mu, double sigma, double eta, bool lower_tail, bool log_p) {
  if (!qgauss_detail::valid(mu,sigma,eta) || std::isnan(q)) return special::kNaN;
  if (eta == 0 || std::isinf(q) || q == mu) return pnorm(q,mu,sigma,lower_tail,log_p);
  const double z = special::scaled_difference(q,mu,sigma);
  if (eta == -1) {
    const double r = special::support_residual(q,mu,sigma,q < mu ? 1 : -1);
    return special::small_tail_probability(.5*std::max(0.,r),q < mu,lower_tail,log_p);
  }
  const double v = (eta*z)*z;
  const double w = v <= -.5 ? qgauss_detail::gap(q,mu,sigma,eta) : 1+v;
  if (w <= 0) return special::small_tail_probability(0,q < mu,lower_tail,log_p);
  if (std::abs(eta) < 1e-8) {
    // The large-df Student integral scales by sqrt(df). At enormous z,
    // integration by parts gives tail = f(z)*w/((1-eta)*|z|) with relative
    // error at most w/((1-eta)*z^2), negligible on this log-tail scale.
    if (std::abs(z) > 1e8) {
      const double ld = qgauss_detail::log_density(q,mu,sigma,eta);
      const double lz = special::log_abs_difference(q,mu)-std::log(sigma);
      const double lw = std::isfinite(w) ? std::log(w) : std::log(eta)+2*lz;
      const double lp = ld+std::log(sigma)+lw-std::log1p(-eta)-lz;
      return special::tail_probability(special::tails_from_log(lp,q < mu),lower_tail,log_p);
    }
    if (std::abs(eta) < 1e-40) return pnorm(q,mu,sigma,lower_tail,log_p);
  }
  if (eta > 0) return plst(q,mu,sigma,1/eta,lower_tail,log_p);
  // On the bounded branch -eta*z^2 is Beta(1/2,(1-1/eta)/2).
  // Convert its odds to a Student variate without first forming the
  // small beta coordinate. This keeps both tails resolved at eta -> 0.
  const double t = std::sqrt(1-eta)*z/std::sqrt(w);
  return plst(t,0,1,1-1/eta,lower_tail,log_p);
}

inline double qqgauss(double p, double mu, double sigma, double eta, bool lower_tail, bool log_p) {
  if (!qgauss_detail::valid(mu,sigma,eta)) return special::kNaN;
  if (eta == 0) return qnorm(p,mu,sigma,lower_tail,log_p);
  const auto tails = special::quantile_log_tails(p,lower_tail,log_p);
  if (!tails.valid) return special::kNaN;
  const double offset = special::probability_minus_half(p,lower_tail,log_p);
  if (offset == 0) return mu;
  const double lp = offset < 0 ? tails.lower : tails.upper;
  const double sign = offset < 0 ? -1 : 1;
  if (lp == special::kNegInf)
    return eta < 0 ? special::support_endpoint(mu,sigma,-sign*std::sqrt(-eta)) : sign*special::kPosInf;
  if (eta == -1) {
    if (std::abs(offset) <= .25 || !std::isfinite(mu+sign*sigma))
      return libm::fma(2*offset,sigma,mu);
    const double s = special::smaller_probability(p,offset < 0,lower_tail,log_p);
    const double endpoint = mu+sign*sigma;
    return std::isnormal(s) ? libm::fma(-sign*2*s,sigma,endpoint)
                           : endpoint-sign*std::exp(std::log(sigma)+std::log(2.)+lp);
  }
  if (eta > 0) {
    // For b=1/(2*eta), u=1/(1+eta*z^2), twice the small tail is
    // I_u(b,1/2) >= u^b/(b B(b,1/2)). Concavity gives
    // log(b B(b,1/2)) <= 2*b*log(2). Every representable x has
    // log(1+eta*z^2) < 3623, even with the smallest subnormal scale.
    const double log_two_p = std::abs(offset) < .25 ? std::log1p(-2*std::abs(offset))
                                                   : lp+std::log(2.);
    if (-eta*log_two_p > 2000) return sign*special::kPosInf;
  } else {
    const double b = .5-.5/eta;
    if (lp < -40*b) {
      // With w=1+eta*z^2, twice the small tail is
      // w^b/(b B(b,1/2)) times (1+O(w)). Keep the leading displacement
      // from the endpoint even if w itself underflows.
      const double lw = (lp+std::log(2*b)+special::lbeta(b,.5))/b;
      const double shift = std::exp(lw+std::log(sigma)-.5*std::log(-eta)-std::log(2.));
      return special::support_endpoint(mu,sigma,-sign*std::sqrt(-eta))-sign*shift;
    }
  }
  if (lp < -1e9 && std::abs(eta) < 1e-8) {
    // Invert the integration-by-parts formula above, with
    // D=log1p(eta*z^2)/(2*eta). At these tail sizes the neglected term
    // moves log|z| by O((|eta| + 1/|log p|)^2). Iterate the log prefactor
    // without subtracting two log probabilities of size 1e9 or larger.
    const double c = qgauss_log_mode(eta)-std::log1p(-eta);
    double D = -lp, z = 0, lz = 0;
    for (int i=0; i<3; ++i) {
      const double v = 2*eta*D;
      if (v > 700) lz = .5*(v-std::log(eta));
      else {
        z = std::sqrt(D)*std::sqrt(2*(std::expm1(v)/v));
        lz = std::log(z);
      }
      if (i == 2 && v > 700) return mu+sign*std::exp(std::log(sigma)+lz);
      D = (c-lz-lp)/(1-eta);
    }
    return libm::fma(sign*sigma,z,mu);
  }
  // The first correction is O(eta*(1+|log p|)) relative to the normal radius.
  if (std::abs(eta)*(1-lp) < 1e-20)
    return qnorm(p,mu,sigma,lower_tail,log_p);
  if (eta > 0) return qlst(p,mu,sigma,1/eta,lower_tail,log_p);
  const double df = 1-1/eta, root = std::sqrt(-eta);
  const double t = student_detail::quantile(p,df,lower_tail,log_p);
  if (std::abs(t) > std::sqrt(df)) {
    // At an endpoint the Student radius may overflow, and the endpoint
    // itself may be zero. Keep the displacement h*(1-1/sqrt(1+df/t^2)).
    const double c = std::sqrt(df)/std::abs(t), r = std::hypot(1.,c);
    const double h = sigma/root;
    if (std::isfinite(h) && std::isfinite(mu+sign*h)) {
      const double endpoint = mu+sign*h;
      const double shift = (h*c)*(c/(r*(r+1)));
      return endpoint-sign*shift;
    }
    return libm::fma(sign/(root*r),sigma,mu);
  }
  const double z = t/std::hypot(std::sqrt(1-eta),root*t);
  return libm::fma(sigma,z,mu);
}

template <typename Rng>
inline double rqgauss(Rng &rng, double mu, double sigma, double eta) {
  if (!qgauss_detail::valid(mu,sigma,eta)) return special::kNaN;
  if (eta == 0 || !std::isfinite(1/eta)) return rnorm(rng,mu,sigma);
  if (eta > 0) return rlst(rng,mu,sigma,1/eta);
  if (eta == -1) return libm::fma(sigma,rng.runif(-1,1),mu);
  const double t = rng.rt(1-1/eta);
  return libm::fma(sigma,t/std::hypot(std::sqrt(1-eta),std::sqrt(-eta)*t),mu);
}

} // namespace distributions
} // namespace cppunivariate
