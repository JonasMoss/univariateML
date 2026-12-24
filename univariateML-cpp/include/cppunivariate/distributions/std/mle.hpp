// Student-t MLE on (mu, sigma, nu).
//
// Reparam phi = (mu, log sigma, log(nu - 2)) — keeps sigma > 0 and nu > 2
// without bounds. Shared scalar log-density via log_dstd_unit (stable gamma ratio),
// independent of the math backend.
//
// Density at (mu, sigma, nu): f(x) = (1/sigma) * f_unit((x-mu)/sigma; nu),
// where f_unit is the standardised t (mean 0, sd 1) used by dstd().

#pragma once
#include "../../core/maximizer_set.hpp"
#include "../../core/outcome.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/face_compare.hpp"
#include "cppunivariate/core/constants.hpp"
#include "../../core/precision.hpp"
#include "../../core/multistart.hpp"

#include "../lst/mle.hpp"
#include "../../core/bfgs.hpp"
#include "../../core/finite_diff.hpp"
#include "../../core/reductions.hpp"
#include "../../core/reparam.hpp"
#include "../../core/span.hpp"
#include "../../core/tie_collapse.hpp"
#include "../norm/mle.hpp"
#include "../norm/dpqr.hpp"
#include "../../special/skewed_densities.hpp"
#include "../../special/special.hpp"

#include <algorithm>
#include <vector>
#include <cmath>
#include <cstddef>
#include <limits>

namespace cppunivariate {

enum class StudentTStatus { Ok = 0, BfgsFailure, InvalidStart, NormalBoundary, DfTwoBoundary, InvalidNu, Unbounded, ScaleBoundary, IterationFailure, CertificateBudget, CertificateTie, NumericalFailure, NonUniqueHeldSd };

struct StudentTResult {
  double mu;
  double sigma;
  double nu;
  double logLik;
  int iterations;
  StudentTStatus status;
  StopDetail stop_detail{};
  bool certified = true;
  bool accuracy_failure = false;
  MaximizerSet maximizers{}; bool singleton_proved = false;
};

// Per-obs nll in phi-space (with z = (x - mu)/sigma, m = nu - 2,
// y = z^2/m, R = 1 + y, sigma = exp(phi[1]), m = exp(phi[2])):
//   nll_per = phi[1] - lgamma((nu+1)/2) + lgamma(nu/2) + (1/2) log(pi m)
//             + (nu+1)/2 * log(R).
// Hessian summed over observations:
//   H[0][0] = (nu+1)/(sigma^2 m) * sum (1 - y_i) / R_i^2
//   H[0][1] = (2(nu+1)/(sigma m)) * sum z_i / R_i^2
//   H[0][2] = (1/(sigma m)) * sum (3 - z_i^2) z_i / R_i^2
//   H[1][1] = 2(nu+1) * sum y_i / R_i^2
//   H[1][2] = (1/m) * sum z_i^2 (3 - z_i^2) / R_i^2
//   H[2][2] = (nu+1)/2 * sum y_i / R_i^2 - sum z_i^2 / R_i
//             + (m/2) * sum log R_i
//             - n * m^2/4 * (trigamma((nu+1)/2) - trigamma(nu/2))
//             - n * m/2 * (digamma((nu+1)/2) - digamma(nu/2)).
// Sympy-derived; verified vs numerical Hessian to machine precision.
struct StudentTCost {
  span x;
  double divisor = 1.0;
  int dim() const { return 3; }
  double operator()(const double *phi) const {
    const double mu = phi[0];
    const double sigma = cppunivariate::from_log(phi[1]);
    const double nu = cppunivariate::from_log_shift(phi[2], 2.0);
    if (!std::isfinite(sigma) || !std::isfinite(nu) || sigma <= 0.0 ||
        nu <= 2.0) {
      return std::numeric_limits<double>::infinity();
    }
    const double log_sigma = std::log(sigma);
    double neg = 0.0;
    for (auto v : x) {
      const double z = (v - mu) / sigma;
      neg += log_sigma - cppunivariate::dens::log_dstd_unit(z, nu);
    }
    return neg/divisor;
  }
  void hessian(const double *phi, double *H) const {
    const double mu = phi[0];
    const double sigma = cppunivariate::from_log(phi[1]);
    const double m = cppunivariate::from_log(phi[2]);  // nu - 2
    const double nu = m + 2.0;
    if (!std::isfinite(sigma) || !std::isfinite(m) || sigma <= 0.0 ||
        m <= 0.0) {
      const double nan = std::numeric_limits<double>::quiet_NaN();
      for (int i = 0; i < 9; ++i) H[i] = nan;
      return;
    }
    double S_invR2 = 0.0;       // sum 1/R^2
    double S_y_invR2 = 0.0;     // sum y / R^2
    double S_z_invR2 = 0.0;     // sum z / R^2
    double S_z2_invR = 0.0;     // sum z^2 / R
    double S_z3_invR2 = 0.0;    // sum z^3 / R^2
    double S_z2_invR2 = 0.0;    // sum z^2 / R^2
    double S_z4_invR2 = 0.0;    // sum z^4 / R^2
    double S_logR = 0.0;        // sum log R
    for (auto v : x) {
      const double z = (v - mu) / sigma;
      const double z2 = z * z;
      const double y = z2 / m;
      const double R = 1.0 + y;
      const double inv_R = 1.0 / R;
      const double inv_R2 = inv_R * inv_R;
      S_invR2 += inv_R2;
      S_y_invR2 += y * inv_R2;
      S_z_invR2 += z * inv_R2;
      S_z2_invR += z2 * inv_R;
      S_z3_invR2 += z * z2 * inv_R2;
      S_z2_invR2 += z2 * inv_R2;
      S_z4_invR2 += z2 * z2 * inv_R2;
      S_logR += std::log(R);
    }
    const double dn = static_cast<double>(x.size());
    const double nu1 = nu + 1.0;
    const double sigma_m = sigma * m;
    const double sigma2_m = sigma * sigma_m;
    // sum (1 - y) / R^2 = sum 1/R^2 - sum y/R^2.
    H[0] = nu1 / sigma2_m * (S_invR2 - S_y_invR2);
    // sum z / R^2.
    H[1] = (2.0 * nu1 / sigma_m) * S_z_invR2;
    // sum (3 - z^2) z / R^2 = 3 sum z/R^2 - sum z^3/R^2.
    H[2] = (3.0 * S_z_invR2 - S_z3_invR2) / sigma_m;
    H[3] = H[1];
    H[4] = 2.0 * nu1 * S_y_invR2;
    // sum z^2 (3 - z^2) / R^2 = 3 sum z^2/R^2 - sum z^4/R^2.
    H[5] = (3.0 * S_z2_invR2 - S_z4_invR2) / m;
    H[6] = H[2];
    H[7] = H[5];
    const double dpsi = cppunivariate::special::digamma(0.5 * nu1) -
                        cppunivariate::special::digamma(0.5 * nu);
    const double dtri = cppunivariate::special::trigamma(0.5 * nu1) -
                        cppunivariate::special::trigamma(0.5 * nu);
    H[8] = 0.5 * nu1 * S_y_invR2 - S_z2_invR + 0.5 * m * S_logR -
           0.25 * m * m * dn * dtri - 0.5 * m * dn * dpsi;
    for (int i=0;i<9;++i) H[i] /= divisor;
  }
};

// Ordinary location-scale t2 in standardized data coordinates. Unlike the
// unit-variance parameterization this face has a finite scale.
struct StudentTTwoCost {
  span x;
  double center, unit;
  int dim() const { return 2; }
  double operator()(const double *theta) const {
    const double scale = std::exp(theta[1]);
    if (!(scale > 0.0) || !std::isfinite(scale))
      return std::numeric_limits<double>::infinity();
    double neg = 0.0;
    for (double v : x) {
      const double w = ((v - center) / unit - theta[0]) / scale;
      neg += std::log(unit) + theta[1] + 1.5 * std::log(2.0) +
             1.5 * std::log1p(w * w / 2.0);
    }
    return neg;
  }
  void gradient(const double *theta, double *g) const {
    const double scale = std::exp(theta[1]);
    g[0] = 0.0;
    g[1] = 0.0;
    for (double v : x) {
      const double w = ((v - center) / unit - theta[0]) / scale;
      g[0] -= 3.0 * w / (scale * (2.0 + w * w));
      g[1] += 1.0 - 3.0 * w * w / (2.0 + w * w);
    }
  }
};

// Evaluate the actual standardized coordinates without a rounded ordinary scale.
inline double student_t_held_loglik(span x,double mu,double sd,double nu) {
  if(!std::isfinite(mu)||!(sd>0)||!std::isfinite(sd)||!(nu>2)||!std::isfinite(nu))return NAN;
  const double c=dens::log_dstd_unit(0,nu),ls=std::log(sd),lm=std::log(nu-2);
  double ll=0;
  for(double v:x){
    if(!std::isfinite(v))return NAN;
    const double distance=std::abs(v-mu);
    const double ld=std::isfinite(distance)?std::log(distance):special::log_sum_exp(std::log(std::abs(v)),std::log(std::abs(mu)));
    const double w=2*(ld-ls)-lm;
    const double tail=w>0?w+std::log1p(std::exp(-w)):std::log1p(std::exp(w));
    ll+=c-ls-.5*(nu+1)*tail;
  }
  return ll;
}
// For a balanced pair with midpoint m and half-gap d, minimize the
// product of the two denominators at fixed shape. With u = mean-m and
// h = (nu-2)*sd^2 the product is (u^2-d^2+h)^2+4*d^2*h.
// If h < d^2 the two optima have u = +/-sqrt(d^2-h). Otherwise only
// the midpoint optimizes, and the existing variance bound excludes it.
inline bool student_t_held_sd_pair(span x, double low, double high, double sd,
                                    double tol, int maxit, StudentTResult& out) {
  // The symmetry proof establishes d/sd > 15. With t = nu-2, the
  // off-center profile has score proportional to
  // 2*(psi((t+3)/2)-psi((t+2)/2)) + 1 + 1/t - log(4*d^2/(sd^2*t)).
  // It decreases strictly on (0,1]. For t in [1,8] the positive
  // terms are bounded by 2+2/3+4/9 < log(900/8), using the integral
  // bound psi1(z) <= 1/z+1/z^2. For 8 <= t < d^2/sd^2 they are
  // bounded by 1+1/8+2/10+4/100 < log(4). Only one root remains.
  const auto half = std::isfinite(high-low) ? (t_cert_detail::I(high)-low)*.5
      : t_cert_detail::I(high)*.5-t_cert_detail::I(low)*.5;
  const auto log_ratio = t_cert_detail::log(half)-t_cert_detail::log(t_cert_detail::I(sd));
  if (!log_ratio.valid()) return false;
  const auto log_four_z2 = t_cert_detail::I(std::log(4.))+log_ratio*2;
  double left=0, right=1;
  const double target=std::min(tol,1e-10)/4;
  int iterations=0;
  for (;iterations<solver_budget(maxit) && right-left>target;++iterations) {
    const double mid=left+(right-left)/2;
    if (!(left<mid && mid<right)) break;
    const double p=special::digamma((mid+3)/2), q=special::digamma((mid+2)/2);
    const auto gamma=t_cert_detail::pad(2*(p-q),2*(p-q));
    const double gamma_pad=t_cert_detail::eps*(1+std::abs(p)+std::abs(q));
    const auto score=t_cert_detail::I(gamma.lo-gamma_pad,gamma.hi+gamma_pad)+1+
        t_cert_detail::I(1)/mid+t_cert_detail::log(t_cert_detail::I(mid))-log_four_z2;
    if (score.valid() && score.lo>0) left=mid;
    else if (score.valid() && score.hi<0) right=mid;
    else break;
  }
  if (!(left>0 && right-left<=target)) return false;
  const t_cert_detail::I t(left,right);
  const auto nu=t+2;
  const auto ratio=t_cert_detail::exp(-log_ratio);
  const auto relative_width=t*t_cert_detail::sq(ratio);
  // Work from the two observations, avoiding cancellation from adding
  // the signed root displacement to a potentially large midpoint.
  const auto inward=half*relative_width/(1+t_cert_detail::root(1-relative_width));
  const std::array<t_cert_detail::I,2> means{t_cert_detail::I(low)+inward,
                                           t_cert_detail::I(high)-inward};
  const auto accurate=[&](const t_cert_detail::I& bounds, double unit) {
    return bounds.valid() && std::max(bounds.mid()-bounds.lo,bounds.hi-bounds.mid())<=tol*unit;
  };
  if (nu.lo<=2 || !accurate(nu,nu.mid())) return false;
  std::array<Point,2> points;
  for (std::size_t i=0;i<means.size();++i) {
    const auto& mean=means[i];
    if (!accurate(mean,std::max(sd,std::abs(mean.mid())))) return false;
    points[i]=Point{{{mean.mid(),sd,nu.mid()}},
                   Enclosure{{{mean.lo,sd,nu.lo}},{{mean.hi,sd,nu.hi}}}};
    if (!std::isfinite(student_t_held_loglik(x,mean.mid(),sd,nu.mid()))) return false;
  }
  const double mean=means[0].mid(), shape=nu.mid();
  StudentTResult result{mean,sd,shape,student_t_held_loglik(x,mean,sd,shape),
                        iterations,StudentTStatus::Ok};
  result.maximizers.dimension=3;
  result.maximizers.arbitrary_choice=true;
  if (result.maximizers.add_points({points.data(),points.size()})!=MaxsetStatus::Ok) return false;
  out=std::move(result);
  return true;
}

inline bool student_t_scale_accurate(double ordinary,double sd,double nu) {
  return ordinary>0&&sd>0&&std::isfinite(sd)&&
    std::abs(std::log(sd)-std::log(ordinary)-.5*(std::log(nu)-std::log(nu-2)))<=5e-9;
}

inline StudentTResult student_t_mle_fixed_nu(span x, double nu, double tol, int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
  const double nan = std::numeric_limits<double>::quiet_NaN();
  if (!std::isfinite(nu) || nu <= 2.0)
    return {nan,nan,nu,nan,0,StudentTStatus::InvalidNu};
  const auto r = lst_mle_fixed_df(x,nu,tol,maxit);
  StudentTStatus status = StudentTStatus::InvalidStart;
  if (r.status == LstStatus::Ok) status = StudentTStatus::Ok;
  if (r.status == LstStatus::Unbounded) status = StudentTStatus::Unbounded;
  if (r.status == LstStatus::ScaleBoundary) status = StudentTStatus::ScaleBoundary;
  if (r.status == LstStatus::IterationFailure) status = StudentTStatus::IterationFailure;
  if (r.status == LstStatus::NumericalFailure) status = StudentTStatus::NumericalFailure;
  auto result=StudentTResult{r.mu,r.sigma*std::sqrt(nu/(nu-2.0)),nu,r.logLik,r.iterations,status};
  result.stop_detail=r.stop_detail;result.certified=r.certified;result.singleton_proved=r.singleton_proved;result.accuracy_failure=r.accuracy_failure;
  if(status==StudentTStatus::Ok&&(!std::isfinite(result.mu)||!std::isfinite(result.sigma)||!(result.sigma>0)||!std::isfinite(result.logLik)||!student_t_scale_accurate(r.sigma,result.sigma,nu))) {
    result.status=StudentTStatus::NumericalFailure;result.mu=NAN;result.sigma=NAN;result.logLik=NAN;
    result.stop_detail.loglik_upper=INFINITY;
    if(std::isfinite(r.mu)&&std::isfinite(r.sigma)&&r.sigma>0&&std::isfinite(r.logLik)) {
      const double margin=256*std::numeric_limits<double>::epsilon()*x.size()*(1+std::abs(r.logLik));
      result.stop_detail.candidates.push_back({{r.mu,r.sigma,nu},r.logLik-margin,r.logLik+margin,StopModel::Lst});
      result.stop_detail.loglik_lower=r.logLik-margin;
    }
  }
  return result;
}

inline StudentTResult student_t_mle_impl(span x, double tol, int maxit, bool standardized) {
  maxit = static_cast<int>(solver_budget(maxit));
  constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
  const std::size_t n = x.size();
  if (n < 2) return {kNaN, kNaN, kNaN, kNaN, 0, StudentTStatus::InvalidStart};

  // For fixed skewness the two side scales are s*xi and s/xi;
  // constants change, but the collapse exponent remains nu*(n-k)-k.
  const std::size_t k = collapse_multiplicity(x);
  if (k > 2*(n-k))
    return {kNaN, kNaN, kNaN, kNaN, 0, StudentTStatus::Unbounded};
  if (k == 2*(n-k))
    return {kNaN, kNaN, kNaN, kNaN, 0, StudentTStatus::ScaleBoundary};

  // Use the same dimensionless optimisation problem in every system of units.
  const auto moments = norm_detail::moments(x);
  if (moments.sd > 0.0 && std::isfinite(moments.sd) &&
      !standardized) {
    std::vector<double> z(n);
    for (std::size_t i = 0; i < n; ++i)
      z[i] = static_cast<double>((static_cast<CPPUNIV_EXTENDED_REAL>(x[i]) - moments.mean) / moments.sd);
    auto r = student_t_mle_impl(span{z.data(), n}, tol, maxit, true);
    r.mu = moments.mean + moments.sd*r.mu;
    r.sigma *= moments.sd;
    r.logLik -= static_cast<double>(n)*std::log(moments.sd);
    return r;
  }

  const double mean_x = cppunivariate::mean(x);
  double var_x = 0.0;
  for (auto v : x) {
    const double d = v - mean_x;
    var_x += d * d;
  }
  var_x /= static_cast<double>(n - 1);
  const double sd_x = std::sqrt(var_x);
  if (!std::isfinite(sd_x) || sd_x <= 0.0) {
    return {kNaN, kNaN, kNaN, kNaN, 0, StudentTStatus::InvalidStart};
  }

  const double dn = static_cast<double>(n);
  const double objective_divisor = n>=100000 ? dn : 1.0;
  StudentTCost cost{x,objective_divisor};
  finite_diff_cost<StudentTCost> fd{cost};
  const double phi0[3] = {mean_x, cppunivariate::to_log(sd_x),
                          cppunivariate::to_log_shift(6.0, 2.0)};

  BfgsControl ctl;
  // BFGS nominates a basin; the final observed-information correction
  // checks accuracy in public coefficient units.
  ctl.grad_tol = 1.220703e-4;
  ctl.maxit = maxit;
  BfgsResult r{}; r.f=INFINITY;
  auto initial = bfgs_minimize(fd, phi0, ctl);
  initial.f *= objective_divisor;
  consider_bfgs_candidate(r,initial,objective_divisor);
  const double normal_sd = sd_x * std::sqrt((dn - 1.0) / dn);
  double kurtosis = 0.0;
  for (double v : x) {
    const double z = (v - mean_x) / normal_sd;
    kurtosis += z * z * z * z / dn;
  }
  if (kurtosis < 3.0) {
    const double start[3] = {mean_x, std::log(normal_sd), std::log(1e4 - 2.0)};
    auto large = bfgs_minimize(fd, start, ctl);
    large.f *= objective_divisor;
    consider_bfgs_candidate(r,large,objective_divisor);
  }

  StudentTTwoCost two{x, mean_x, normal_sd};
  BfgsResult face;
  face.f = std::numeric_limits<double>::infinity();
  // Mean and empirical quartile starts, each refined by t2 EM. EM supplies
  // a scale adapted to tight clusters before the two-dimensional BFGS fit.
  std::vector<double> sorted;
  for (double v : x) sorted.push_back((v - mean_x) / normal_sd);
  std::sort(sorted.begin(), sorted.end());
  for (double location : {0.0, sorted[n / 4], sorted[n / 2], sorted[3 * n / 4]}) {
    double scale = 1.0;
    for (int j = 0; j < maxit; ++j) {
      double weights = 0.0, weighted = 0.0;
      for (double v : sorted) {
        const double w = (v - location) / scale;
        const double weight = 3.0 / (2.0 + w * w);
        weights += weight;
        weighted += weight * v;
      }
      const double next = weighted / weights;
      double variance = 0.0;
      for (double v : sorted) {
        const double w = (v - location) / scale;
        variance += 3.0 / (2.0 + w * w) * (v - next) * (v - next);
      }
      location = next;
      scale = std::sqrt(variance / dn);
    }
    const double start[2] = {location, std::log(scale)};
    auto candidate = bfgs_minimize(two, start, ctl);
    consider_bfgs_candidate(face,candidate);
  }
  if (!std::isfinite(r.f) && !std::isfinite(face.f))
    return {kNaN,kNaN,kNaN,kNaN,0,StudentTStatus::BfgsFailure};
  const double normal_ll = -dn * (std::log(normal_sd) +
      0.5 * (std::log(2.0 * cppunivariate::pi) + 1.0));
  // Absolute log-likelihood tie tolerance, scaled per observation. Prefer
  // a face within 1e-8 per observation of the best numerical fit; normal
  // takes precedence if the two faces tie. This is a multistart numerical
  // comparison, not an exhaustive global stationary-point certificate.
  const double tie = 1e-8 * dn;
  const double interior_ll = std::isfinite(r.f) ? -r.f : -INFINITY;
  if(face_numerical_tie(normal_ll,interior_ll,tie) || face_numerical_tie(-face.f,interior_ll,tie) || face_numerical_tie(normal_ll,-face.f,tie)) return {kNaN,kNaN,kNaN,kNaN,0,StudentTStatus::BfgsFailure};
  if (normal_ll >= interior_ll - tie && normal_ll >= -face.f - tie) {
    return {mean_x, normal_sd, INFINITY, normal_ll, r.iterations,
            StudentTStatus::NormalBoundary};
  }
  if (-face.f >= interior_ll - tie) {
    return {mean_x + normal_sd * face.theta[0], INFINITY, 2.0, -face.f,
            face.iterations, StudentTStatus::DfTwoBoundary};
  }

  const double mu = r.theta[0];
  const double sigma = cppunivariate::from_log(r.theta[1]);
  const double nu = cppunivariate::from_log_shift(r.theta[2], 2.0);
  const double logLik = -r.f;

  if (r.status != BfgsStatus::Ok && !(std::isfinite(r.grad_norm) && r.grad_norm < 1e-3)) {
    return {mu, sigma, nu, logLik, r.iterations, StudentTStatus::BfgsFailure};
  }
  return {mu, sigma, nu, logLik, r.iterations, StudentTStatus::Ok};
}

inline StudentTResult student_t_mle_certified(span x, double tol, int maxit,std::int64_t budget=-1,bool allow_fallback=false) {
  maxit = static_cast<int>(solver_budget(maxit));
  if(!(tol>0)||!std::isfinite(tol))return {NAN,NAN,NAN,NAN,0,StudentTStatus::InvalidStart};
  if(budget<0)budget=certificate_budget(maxit);
  // Keep the global enclosure at basin resolution. The representative's
  // coefficient accuracy is established by the information correction below.
  const auto c=t_certificate(x,2,budget,maxit,1e-6);
  StudentTStatus status=StudentTStatus::NumericalFailure;
  switch(c.status){
    case TCertificateStatus::Finite:status=StudentTStatus::Ok;break;
    case TCertificateStatus::Normal:status=StudentTStatus::NormalBoundary;break;
    case TCertificateStatus::TTwo:status=StudentTStatus::DfTwoBoundary;break;
    case TCertificateStatus::Collapse:status=StudentTStatus::ScaleBoundary;break;
    case TCertificateStatus::Unbounded:status=StudentTStatus::Unbounded;break;
    case TCertificateStatus::Budget:status=StudentTStatus::CertificateBudget;break;
    case TCertificateStatus::Tie:status=StudentTStatus::CertificateTie;break;
    case TCertificateStatus::InvalidData:status=StudentTStatus::InvalidStart;break;
    default:break;
  }
  double sd=c.scale;
  if(status==StudentTStatus::Ok){
    t_cert_detail::I v(c.coefficient_lower[2],c.coefficient_upper[2]),scale(c.coefficient_lower[1],c.coefficient_upper[1]);
    const double unit=c.scale;
    t_cert_detail::I box=t_cert_detail::scale_units(t_cert_detail::I(scale.lo/unit,scale.hi/unit)/t_cert_detail::root(1-t_cert_detail::I(2)/v),unit);
    if(!box.valid()||box.lo<=0||v.lo<=2||box.hi-box.lo>1e-6*box.mid())status=StudentTStatus::NumericalFailure;
    else sd=box.mid();
  }
  if(status==StudentTStatus::DfTwoBoundary)sd=INFINITY;
  StudentTResult r{c.mu,sd,c.nu,c.logLik,c.profiles,status};r.stop_detail=c.stop_detail;r.singleton_proved=status==StudentTStatus::Ok;
  if(status==StudentTStatus::NormalBoundary && r.stop_detail.limit_coef.size()==2) {
    double ll=0;for(double v:x)ll+=distributions::dnorm(v,r.stop_detail.limit_coef[0],r.stop_detail.limit_coef[1],true);
    r.logLik=ll;r.stop_detail.limit_loglik=ll;
    for(auto& candidate:r.stop_detail.candidates)
      if(candidate.model==StopModel::Norm && candidate.coef==r.stop_detail.limit_coef)
        candidate.loglik_lower=candidate.loglik_upper=ll;
  }
  // The global enclosure identifies the maximizer's basin. Refine its
  // representative with a positive-definite observed-information correction.
  if (r.status==StudentTStatus::Ok &&
      !t_local_accuracy::refine(r,x,NAN,NAN,NAN,tol,maxit,true,r.nu,c.scale)) {
    r.status=StudentTStatus::NumericalFailure;
    r.accuracy_failure=true;
    record_accuracy(r,tol,{r.mu,r.sigma,r.nu},{std::max(std::abs(r.mu),r.sigma),r.sigma,r.nu});
  }
  if(allow_fallback && (r.status==StudentTStatus::NumericalFailure ||
     r.status==StudentTStatus::CertificateTie ||
     (r.status==StudentTStatus::CertificateBudget && maxit>=200)) &&
     t_local_accuracy::joint_fallback(r,x,tol,maxit,true,r.nu)) {
    r.status=StudentTStatus::Ok;
  }
  return r;
}


inline StudentTResult student_t_mle(span x,double tol=1e-10,int maxit=200){
  maxit = static_cast<int>(solver_budget(maxit));return student_t_mle_certified(x,tol,maxit,-1,true);}

inline StudentTResult student_t_mle_held(span x,double tol,int maxit,double mean,double sd,double nu) {
  maxit = static_cast<int>(solver_budget(maxit));
  if(std::isnan(mean)&&std::isnan(sd))return std::isnan(nu)?student_t_mle(x,tol,maxit):student_t_mle_fixed_nu(x,nu,tol,maxit);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  auto profile=[&](double d){
    const double s=std::isnan(sd)?sd:sd*std::sqrt((d-2)/d);
    if(!std::isnan(sd)&&sd>0&&std::isfinite(sd)&&!std::isnormal(s)) {
      StudentTResult stopped{NAN,sd,d,NAN,0,StudentTStatus::NumericalFailure};
      if(x.empty())return stopped;
      bool constant=true;for(double v:x)if(v!=x[0])constant=false;
      const double m=std::isnan(mean)?x[0]:mean;
      const double ll=student_t_held_loglik(x,m,sd,d);
      if(std::isfinite(ll)) {
        if((!std::isnan(mean)||constant)&&tol>0&&std::isfinite(tol)&&maxit>0)
          return StudentTResult{m,sd,d,ll,0,StudentTStatus::Ok};
        const double margin=256*std::numeric_limits<double>::epsilon()*x.size()*(1+std::abs(ll)+x.size()*(4+std::abs(std::log(sd))+std::abs(std::log(d-2))));
        stopped.stop_detail.candidates.push_back({{m,sd,d},ll-margin,ll+margin,StopModel::None});
        stopped.stop_detail.loglik_lower=ll-margin;
      }
      stopped.stop_detail.loglik_upper=INFINITY;return stopped;
    }
    const auto r=lst_detail::conditional(x,d,mean,s,tol,maxit,!std::isnan(nu));
    StudentTStatus status=StudentTStatus::InvalidStart;
    if(r.status==LstStatus::Ok)status=StudentTStatus::Ok;
    if(r.status==LstStatus::Unbounded)status=StudentTStatus::Unbounded;
    if(r.status==LstStatus::ScaleBoundary)status=StudentTStatus::ScaleBoundary;
    if(r.status==LstStatus::IterationFailure)status=StudentTStatus::IterationFailure;
    if(r.status==LstStatus::CertificateBudget)status=StudentTStatus::CertificateBudget;
    if(r.status==LstStatus::CertificateTie)status=StudentTStatus::CertificateTie;
    if(r.status==LstStatus::NumericalFailure)status=StudentTStatus::NumericalFailure;
    auto result=StudentTResult{r.mu,std::isnan(sd)?r.sigma*std::sqrt(d/(d-2)):sd,d,r.logLik,r.iterations,status};
    result.stop_detail=r.stop_detail;result.certified=r.certified;result.singleton_proved=r.singleton_proved;result.accuracy_failure=r.accuracy_failure;
    if(status==StudentTStatus::Ok&&(!std::isfinite(result.mu)||!std::isfinite(result.sigma)||!(result.sigma>0)||!std::isfinite(result.logLik)||(std::isnan(sd)&&!student_t_scale_accurate(r.sigma,result.sigma,d)))) {
      result.status=StudentTStatus::NumericalFailure;result.mu=NAN;result.sigma=NAN;result.logLik=NAN;
      result.stop_detail.loglik_upper=INFINITY;
      if(std::isfinite(r.mu)&&std::isfinite(r.sigma)&&r.sigma>0&&std::isfinite(r.logLik)) {
        const double margin=256*std::numeric_limits<double>::epsilon()*x.size()*(1+std::abs(r.logLik));
        result.stop_detail.candidates.push_back({{r.mu,r.sigma,d},r.logLik-margin,r.logLik+margin,StopModel::Lst});
        result.stop_detail.loglik_lower=r.logLik-margin;
      }
    }
    for(auto& candidate:result.stop_detail.candidates) {
      if(candidate.model==StopModel::Lst && candidate.coef.size()==3) {
        const double transformed=std::isnan(sd)?candidate.coef[1]*std::sqrt(d/(d-2)):sd;
        if(!std::isnan(sd)&&std::isfinite(transformed)&&transformed>0&&student_t_scale_accurate(candidate.coef[1],transformed,d)) {
          const double value=student_t_held_loglik(x,candidate.coef[0],transformed,d);
          const double margin=256*std::numeric_limits<double>::epsilon()*x.size()*(1+std::abs(value)+x.size()*(4+std::abs(std::log(transformed))+std::abs(std::log(d-2))));
          if(std::isfinite(value)&&std::isfinite(margin)) {
            candidate.coef[1]=transformed;candidate.model=StopModel::None;
            candidate.loglik_lower=value-margin;candidate.loglik_upper=value+margin;
          }
        }
      }
    }
    return result;
  };
  if(!std::isnan(nu)) {
    if(!(nu>2)||!std::isfinite(nu))return {nan,nan,nu,nan,0,StudentTStatus::InvalidNu};
    return profile(nu);
  }
  if(x.empty())return {nan,nan,nan,nan,0,StudentTStatus::InvalidStart};
  if(!(tol>0)||!std::isfinite(tol)||maxit<1 ||
     (!std::isnan(mean)&&!std::isfinite(mean)) ||
     (!std::isnan(sd)&&(!(sd>0)||!std::isfinite(sd))))
    return {NAN,NAN,NAN,NAN,0,StudentTStatus::InvalidStart};
  for(double v:x)if(!std::isfinite(v))return {NAN,NAN,NAN,NAN,0,StudentTStatus::InvalidStart};
  const std::size_t k=std::isnan(mean)?collapse_multiplicity(x):static_cast<std::size_t>(std::count(x.begin(),x.end(),mean));
  if(k>2*(x.size()-k)) {
    StudentTResult unbounded{nan,nan,nan,INFINITY,0,StudentTStatus::Unbounded};
    unbounded.stop_detail.loglik_lower=INFINITY;unbounded.stop_detail.loglik_upper=INFINITY;return unbounded;
  }
  bool scalar_unresolved=false;
  StudentTResult scalar_refusal{NAN,NAN,NAN,NAN,0,StudentTStatus::NumericalFailure};
  if(!std::isnan(mean)&&!std::isnan(sd)) {
    const auto c=t_shape_detail::solve(x,mean,sd,true,maxit,tol);
    const auto status=c.status==0?StudentTStatus::Ok:c.status==1?StudentTStatus::NormalBoundary:
      c.status==2?StudentTStatus::CertificateBudget:c.status==3?StudentTStatus::CertificateTie:
      c.status==5?StudentTStatus::ScaleBoundary:StudentTStatus::NumericalFailure;
    StudentTResult result{mean,sd,c.shape,c.loglik,c.evaluations,status};result.stop_detail=c.detail;
    if(c.status==0||c.status==1||c.status==5||tol<std::numeric_limits<double>::epsilon())return result;
    scalar_unresolved=true;scalar_refusal=result;

  }
  if(std::isnan(mean)&&!std::isnan(sd)) {
    const auto proof=t_symmetry_detail::held_sd(x,sd);
    if(proof.outcome==1){
      StudentTResult tied{NAN,NAN,NAN,NAN,proof.evaluations,StudentTStatus::NonUniqueHeldSd};
      if (student_t_held_sd_pair(x,proof.detail.candidates[0].coef[0],
                                 proof.detail.candidates[1].coef[0],sd,tol,maxit,tied)) return tied;
      tied.stop_detail=proof.detail;return tied;
    }
  }
  const auto normal_proof=t_signed_detail::solve(x,mean,sd,true,maxit);
  if(normal_proof.proved){
    const auto& c=normal_proof.detail.limit_coef;
    StudentTResult result{c[0],c[1],INFINITY,normal_proof.detail.limit_loglik,normal_proof.evaluations,StudentTStatus::NormalBoundary};
    result.stop_detail=normal_proof.detail;return result;
  }
  auto joint_budget=certificate_budget(maxit)-normal_proof.evaluations;
  if(std::isfinite(mean) && std::isnan(sd) && normal_proof.coefficient_lower>0 &&
     k<2*(x.size()-k)) {
    std::vector<double> sorted(x.begin(),x.end());
    std::sort(sorted.begin(),sorted.end());
    if(t_symmetry_detail::symmetric({sorted.data(),sorted.size()},mean)) {
      // At each fixed shape the unique joint nuisance optimum is fixed
      // by reflection. The full-domain finite certificate thus also
      // covers the held-mean domain.
      const auto budget=joint_budget;
      joint_budget=0;
      auto joint=student_t_mle_certified(x,tol,maxit,budget);
      if(joint.status==StudentTStatus::Ok && joint.certified) {
        joint.mu=mean;
        if(t_local_accuracy::refine(joint,x,mean,NAN,NAN,tol,maxit,true,joint.nu)) {
          joint.iterations+=normal_proof.evaluations;
          return joint;
        }
      }
    }
  }
  std::vector<double> grid;for(double t=-18;t<=16;t+=.5)grid.push_back(t);
  StopDetail nomination;nomination.loglik_upper=INFINITY;
  const auto optimum=lst_detail::maximize([&](double a){
    const double shape=2+std::exp(a);const auto point=profile(shape);
    t_shape_detail::retain_candidates(point.stop_detail,nomination);
    if(nomination.candidates.empty())t_shape_detail::retain_point(x,
      std::isfinite(point.mu)?point.mu:(std::isnan(mean)?x[0]:mean),
      std::isfinite(point.sigma)&&point.sigma>0?point.sigma:(std::isnan(sd)?1.:sd),shape,true,nomination);
    return point.logLik;
  },grid,1e-8,maxit);
  if(!optimum.converged){
    if(scalar_unresolved)return scalar_refusal;
    StudentTResult failed{nan,nan,nan,nan,maxit,StudentTStatus::IterationFailure};
    failed.stop_detail=nomination;return failed;
  }
  auto best=profile(2+std::exp(optimum.point));
  if(best.status==StudentTStatus::Ok) {
    StopDetail point;t_shape_detail::retain_point(x,best.mu,best.sigma,best.nu,true,point);
    const auto normal=norm_mle(x,mean,sd);
    const auto normal_point=t_shape_detail::normal_point(x,normal.mean,normal.sd);
    double lower_value=-INFINITY;StopDetail lower_point;
    if(std::isnan(sd)) {
      const auto lower=lst_detail::conditional(x,2,mean,nan,tol,maxit);
      lower_value=lower.logLik;
      t_shape_detail::retain_point(x,lower.mu,lower.sigma,2,false,lower_point);
      if(lower.status==LstStatus::Ok){lower_point.limit_model=StopModel::Lst;lower_point.limit_coef={lower.mu,lower.sigma,2};}
    }
    if(k==2*(x.size()-k)) {
      double atom=mean;
      if(std::isnan(atom)){std::vector<double> y(x.begin(),x.end());std::sort(y.begin(),y.end());atom=y[y.size()/2];}
      t_cert_detail::Sum terms;
      for(double v:x)if(v!=atom)terms.add(t_cert_detail::log(t_cert_detail::I(std::abs(v-atom)))*3);
      const auto value=t_cert_detail::I(-static_cast<double>(x.size()))*std::log(2.)-terms.get();
      if(value.valid()){
        lower_value=value.mid();lower_point.limit_model=StopModel::TCollapsePath;lower_point.limit_coef={atom,2};
        lower_point.loglik_lower=value.lo;lower_point.candidates={{{atom,2},value.lo,value.hi,StopModel::TCollapsePath}};
      }
    }
    const auto disproved=[&](const StopDetail& face){
      if(face.candidates.empty())return false;
      const double upper=face.candidates.front().loglik_upper;
      if(!point.candidates.empty()&&point.loglik_lower>upper)return true;
      if(scalar_unresolved)for(const auto& candidate:scalar_refusal.stop_detail.candidates)
        if(candidate.loglik_lower>upper)return true;
      for(const auto& candidate:normal_proof.detail.candidates)if(candidate.loglik_lower>upper)return true;
      return false;
    };
    const double tie=1e-8*x.size();
    if(!(normal_proof.coefficient_lower>0)&&normal.logLik>=best.logLik-tie&&normal.logLik>=lower_value-tie&&!disproved(normal_point)&&
       (normal_point.candidates.empty()||lower_point.candidates.empty()||!(lower_point.loglik_lower>normal_point.candidates.front().loglik_upper))){
      StudentTResult result{normal.mean,normal.sd,INFINITY,normal.logLik,0,StudentTStatus::NormalBoundary};
      result.certified=false;result.stop_detail=normal_point;
      result.stop_detail.limit_model=StopModel::Norm;result.stop_detail.limit_coef={normal.mean,normal.sd};
      result.stop_detail.limit_loglik=normal.logLik;
      result.stop_detail.candidates.insert(result.stop_detail.candidates.begin(),point.candidates.begin(),point.candidates.end());
      return result;
    }
    if(lower_value>=best.logLik-tie&&!disproved(lower_point)&&
       (normal_point.candidates.empty()||lower_point.candidates.empty()||!(normal_point.loglik_lower>lower_point.candidates.front().loglik_upper))){
      StudentTResult result{mean,INFINITY,2,lower_value,0,
        k==2*(x.size()-k)?StudentTStatus::ScaleBoundary:StudentTStatus::DfTwoBoundary};
      result.certified=false;result.stop_detail=lower_point;result.stop_detail.limit_loglik=lower_value;
      result.stop_detail.loglik_upper=INFINITY;
      result.stop_detail.candidates.insert(result.stop_detail.candidates.begin(),point.candidates.begin(),point.candidates.end());
      return result;
    }
    StopDetail alternative=normal_point;
    bool wrong=t_shape_detail::dominated(point,alternative);
    if(!wrong)wrong=t_shape_detail::dominated(point,lower_point);
    if(!wrong&&scalar_unresolved)wrong=t_shape_detail::dominated(point,scalar_refusal.stop_detail);
    if(!wrong)wrong=t_shape_detail::dominated(point,normal_proof.detail);
    if(wrong){best.status=StudentTStatus::NumericalFailure;best.stop_detail=point;return best;}
  }
  const bool held_location=std::isfinite(mean)&&std::isnan(sd)&&normal_proof.coefficient_lower>0;
  const bool held_scale=std::isnan(mean)&&std::isfinite(sd);
  if(best.status==StudentTStatus::Ok && joint_budget>0 && (held_location || held_scale)) {
    auto verified=best;
    if(t_local_accuracy::refine(verified,x,mean,sd,nu,tol,maxit,true,verified.nu)) {
      const int work=held_location?
        t_cert_detail::held_profile::certify_location(x,mean,verified.sigma,verified.nu,
          true,tol,maxit,joint_budget):
        t_cert_detail::held_profile::certify(x,verified.mu,sd,verified.nu,
          true,tol,maxit,joint_budget);
      if(work>0){verified.certified=true;verified.iterations+=work;return verified;}
    }
  }
  // Unclosed comparisons retain the checked numerical nomination.
  best.certified=false;
  return best;
}
inline StudentTResult student_t_mle(span x,double tol,int maxit,double mean,double sd,double nu) {
 auto r=student_t_mle_held(x,tol,maxit,mean,sd,nu);
 if(r.status==StudentTStatus::Ok&&!r.certified && !t_local_accuracy::refine(r,x,mean,sd,nu,tol,maxit,true,r.nu)){r.status=StudentTStatus::NumericalFailure;r.accuracy_failure=true;{if(r.sigma>0 && r.nu>2)record_accuracy(r,tol,{r.mu,r.sigma,r.nu},{std::isnan(mean)?std::max(std::abs(r.mu),r.sigma):0,std::isnan(sd)?r.sigma:0,std::isnan(nu)?r.nu:0});else{r.stop_detail.accuracy_stop=AccuracyStop::None;r.stop_detail.attainable_tol=NAN;}}}
 return r;
}
} // namespace cppunivariate

namespace cppunivariate {
inline bool family_point(const StudentTResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 3 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]) && c.coef[1] > 0 && c.coef[2] > 0;
}
// Certificate ties list witnesses with likelihood bounds; the held-sd symmetry
// proof's candidates are likelihood witnesses, not accurate maximizers (README).
inline bool accurate_point(const StudentTResult&, const FitCandidate&) { return false; }
inline FitOutcome outcome(const StudentTResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.accuracy_failure) return FitOutcome::failure(OutcomeReason::NoConvergence);
  switch (r.status) {
    case StudentTStatus::Ok: return r.maximizers.size ? FitOutcome::estimate(r.certified, false) :
        (r.singleton_proved ? FitOutcome::singleton(r.certified) : FitOutcome::unknown_cardinality(r.certified));
    case StudentTStatus::BfgsFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case StudentTStatus::InvalidStart: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case StudentTStatus::NormalBoundary: return FitOutcome::limit(r.certified);
    case StudentTStatus::DfTwoBoundary: return FitOutcome::limit(r.certified);
    case StudentTStatus::InvalidNu: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case StudentTStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case StudentTStatus::ScaleBoundary: return FitOutcome::nonexistence(OutcomeReason::Unattained);
    case StudentTStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case StudentTStatus::CertificateBudget: return FitOutcome::budget();
    case StudentTStatus::CertificateTie: return comparison_outcome_of(r);
    case StudentTStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
    case StudentTStatus::NonUniqueHeldSd: return equal_faces_outcome(r.stop_detail, r.certified);
  }
  return {};
}
} // namespace cppunivariate
