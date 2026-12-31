// Conditional likelihoods for the ordinary power generalized Weibull.
#pragma once
#include "dpqr.hpp"
#include "../weibull/mle.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace cppunivariate {

enum class PgwStatus {
  Ok, InvalidInput, InvalidArgument, Unbounded, ThresholdBoundary,
  PowerGompertzBoundary, IterationFailure, NumericalFailure, Budget, Unresolved
};

struct PgwResult {
  double scale = NAN, shape = NAN, exponent = NAN, logLik = NAN;
  int iterations = 0;
  PgwStatus status = PgwStatus::NumericalFailure;
  bool certified = false;
  StopDetail stop_detail{};
};

inline FitOutcome outcome(const PgwResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance)
    return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning)
    return FitOutcome::failure(OutcomeReason::Conditioning);
  switch (r.status) {
    case PgwStatus::Ok: return r.certified ? FitOutcome::singleton(true) : FitOutcome::undetermined();
    case PgwStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case PgwStatus::PowerGompertzBoundary:
    case PgwStatus::ThresholdBoundary: return FitOutcome::limit(r.certified);
    case PgwStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case PgwStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case PgwStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case PgwStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
    case PgwStatus::Budget: return FitOutcome::budget();
    case PgwStatus::Unresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
  }
  return {};
}

namespace pgw_detail {

inline PgwResult stop(PgwStatus status, int iterations = 0) {
  PgwResult r;
  r.status = status;
  r.iterations = iterations;
  r.stop_detail.budget_exhausted = status == PgwStatus::Budget;
  if (status == PgwStatus::Unbounded)
    r.logLik = r.stop_detail.loglik_lower = r.stop_detail.loglik_upper = INFINITY;
  return r;
}

inline double scaled_exp(double a, double v) {
  return std::abs(v) < 600 ? a*std::exp(v) : std::exp(std::log(a)+v);
}

struct Data {
  span x;
  double a, b, tol;
  int cap;
  double lo, hi, anchor, width, logsum = 0;
  std::size_t ties = 0;
  std::vector<double> y;
  bool free_a() const { return std::isnan(a); }
  bool free_b() const { return std::isnan(b); }
  double n() const { return static_cast<double>(x.size()); }

  Data(span sample, double scale, double shape, double precision, int budget, double held_c=NAN)
      : x(sample), a(scale), b(shape), tol(precision), cap(budget) {
    const auto bounds = std::minmax_element(x.begin(),x.end());
    lo = *bounds.first;
    hi = *bounds.second;
    // At small held c, b grows like 1/c and only the minimum has
    // appreciable intercept curvature. Center there so eliminating the
    // intercept does not subtract two terms of order b^2.
    anchor = free_a() ? (free_b() && held_c<.01 ? lo : hi) : a;
    width = distributions::pgw_log_ratio(hi,lo);
    ExtendedReal sum = 0;
    y.reserve(x.size());
    for (double v : x) {
      y.push_back(distributions::pgw_log_ratio(v,anchor));
      sum += std::log(v);
      if (v == lo) ++ties;
    }
    logsum = static_cast<double>(sum);
  }

  // A steep optimum can move substantially in likelihood on rounding the
  // scale. Always evaluate the returned coefficients on the original data.
  PgwResult publish(double scale, double shape, double c, bool free_c,
                    int it, bool certified = true) const {
    if (!distributions::pgw_parameters(scale,shape,c))
      return stop(PgwStatus::NumericalFailure,it);
    ExtendedReal ll = 0;
    for (double v : x) ll += distributions::dpgw(v,scale,shape,c,true);
    if (!std::isfinite(static_cast<double>(ll))) return stop(PgwStatus::NumericalFailure,it);
    PgwResult r{scale,shape,c,static_cast<double>(ll),it,PgwStatus::Ok,certified};
    if (free_a() || free_b() || free_c) {
      record_accuracy(r,tol,{scale,shape,c},{free_a()?scale:0,free_b()?shape:0,free_c?c:0});
      if (r.stop_detail.accuracy_stop != AccuracyStop::None) r.status = PgwStatus::NumericalFailure;
    }
    return r;
  }
};

// With fixed a,b put d_i = L(b log(x_i/a)). On the threshold face use
// d_i = log(x_i/s) instead. Both roots solve sum u_i expm1(u_i) = n,
// u_i = k d_i. Normalize by the largest d_i before taking any powers.
struct Root {
  double k = NAN, ll = NAN, slope = NAN;
  int it = 0;
};

inline Root rate_root(const Data& data, bool threshold, bool at_min = false) {
  const double anchor = (data.free_a() || at_min) ? data.lo : data.a;
  const double D = distributions::pgw_log_ratio(data.hi,anchor);
  const double log_max = threshold ? std::log(D) : special::log_softplus_product(data.b,D);
  if (!std::isfinite(log_max)) return {};
  std::vector<double> t;
  t.reserve(data.x.size());
  for (double v : data.x) {
    const double y = distributions::pgw_log_ratio(v,anchor);
    t.push_back(threshold ? y/D : std::exp(special::log_softplus_product(data.b,y)-log_max));
  }
  double low = 0, high = 1+std::log1p(data.n()), r = 1;
  for (int it = 1; it <= data.cap; ++it) {
    ExtendedReal score = -data.n(), derivative = 0, loss = 0, slope = 0;
    for (double w : t) {
      const double u = r*w, e = std::expm1(u);
      score += u*e;
      derivative += w*(e+u*(1+e));
      loss += e-u;
      slope += e;
    }
    const double step = static_cast<double>(score/derivative);
    if (std::abs(step) <= std::max(4e-16,std::min(1e-14,data.tol/8))*r) {
      const double logk = std::log(r)-log_max;
      return {std::exp(logk),data.n()*logk-static_cast<double>(loss),
              static_cast<double>(slope),it};
    }
    if (score > 0) high = r;
    else low = r;
    const double next = r-step;
    r = low < next && next < high ? next : (low+high)/2;
  }
  return {};
}

// z_i = w - p + b*y_i for free scale, b*y_i otherwise. p = log c,
// w = log c + b log(anchor/a). At p = +infinity this is the analytic
// power-Gompertz face. Use relative increments in b and unit shifts in w.
struct Point {
  double p, w, b;
  double ll = -INFINITY;
  int it = 0;
  bool ok = false;
};

struct Term {
  double u, t, q, r;
};

inline Term term(double w, double z, double p) {
  if (z < -36) {
    const double t = std::exp(w);
    return {t,t,std::exp(z),1};
  }
  const double L = special::softplus(z);
  const double c = std::exp(p), q = std::exp(-special::softplus(-z));
  return {c*L,c*q,q,std::exp(-L)};
}

struct Info {
  ExtendedReal l=0, m=0, s=0, mm=0, ms=0, ss=0, g=0, mg=0, sg=0, gg=0;

  double det() const { return static_cast<double>(mm*ss-ms*ms); }
  double dm() const { return static_cast<double>((ss*m-ms*s)/det()); }
  double ds() const { return static_cast<double>((mm*s-ms*m)/det()); }
  double profile_info() const {
    return static_cast<double>(gg-(ss*mg*mg-2*ms*mg*sg+mm*sg*sg)/det());
  }
};

inline Info evaluate(const Data& data, const Point& x) {
  Info f;
  f.s = f.ss = data.n();
  f.l = data.n()*std::log(x.b);
  for (double y : data.y) {
    const double d = x.b*y;
    const double w = (data.free_a() ? x.w : x.p)+d;
    const double z = data.free_a() ? w-x.p : d;
    const auto u = term(w,z,x.p);
    if (!(u.u < 710)) { f.l = -INFINITY; return f; }
    const double e = std::expm1(u.u);
    const double score = u.r-u.t*e;
    const double A = (u.q+u.t*e)*u.r+u.t*u.t*(1+e);
    const double C = e+u.u*(1+e);
    f.l += (z < 0 ? w-special::softplus(z) : x.p-special::softplus(-z))+(u.u-e);
    f.m += score;
    f.s += d*score;
    f.mm += A;
    f.ms += d*A;
    f.ss += d*d*A;
    f.g += 1-u.u*e;
    f.mg += u.t*C;
    f.sg += d*u.t*C;
    f.gg += u.u*C;
  }
  if (!data.free_a()) { f.m = f.ms = f.mg = 0; f.mm = 1; }
  if (!data.free_b()) { f.s = f.ms = f.sg = 0; f.ss = 1; }
  return f;
}

inline double scale_at(const Data& data, const Point& x) {
  return data.free_a() ? scaled_exp(data.anchor,(x.p-x.w)/x.b) : data.a;
}

// At fixed a the score in b is strictly decreasing. Work with b times
// that score and b^2 times its information to avoid dividing by small b.
// If a exceeds every observation and c is large, start where the largest
// u is near one. Starting at b=1/range can overflow the first exponential.
inline Point shape_root(const Data& data, double p) {
  const double y = distributions::pgw_log_ratio(data.hi,data.a);
  const double range = std::max(std::abs(y),std::abs(distributions::pgw_log_ratio(data.lo,data.a)));
  double b = y<0 && p>1 ? -p/y : 1/range;
  ExtendedReal sum = 0;
  for (double t : data.y) sum += t;
  const double c = std::exp(p);
  const double E = c<1000 ? std::exp(c*std::log(2.)) : INFINITY;
  const double intercept = .5*(1-c*(E-1));
  if (y>=0 && p>0) {
    b *= std::exp(-p);
    if (sum>0 && intercept<0)
      b = std::min(b,static_cast<double>(-data.n()/(sum*intercept)));
  }
  double low = 0, high = INFINITY;
  Point x{p,0,b};
  for (int i=1; i<=data.cap; ++i) {
    x.it = i;
    if (!(x.b>0 && std::isfinite(x.b))) break;
    const auto f = evaluate(data,x);
    x.ll = static_cast<double>(f.l);
    double next = NAN;
    if (std::isfinite(x.ll)) {
      // For a nearly geometric-centered sample and a large exponent,
      // the two sides cancel to many digits. Sum Q(z)-Q(0) directly.
      ExtendedReal score = f.s;
      if (x.b*range<.01 && c>2 && std::isfinite(intercept)) {
        score = data.n()+x.b*sum*intercept;
        for (double v : data.y) {
          const double z = x.b*v, dq = .5*std::tanh(z/2);
          const double du = c*std::log1p(.5*std::expm1(z));
          score -= z*((1+c*(E-1))*dq+c*(.5+dq)*E*std::expm1(du));
        }
      }
      const double step = static_cast<double>(score/f.ss);
      if (std::abs(step)<=std::max(8e-16,std::min(1e-13,data.tol/16))) {
        x.ok = true;
        return x;
      }
      if (score>0) low=x.b;
      else high=x.b;
      next=x.b*(1+step);
    } else if (y<0) low=x.b;
    else high=x.b;
    x.b = low<next && next<high ? next : std::isinf(high) ? 2*low : (low+high)/2;
  }
  return x;
}

// Strict conditional concavity makes a zero of the two scores sufficient.
// Start with u_max near one. Backtrack the affine Newton step until it
// increases the likelihood. The last step is measured in public log units.
inline Point conditional(const Data& data, double p, Point x={0,0,0}) {
  if (!data.free_a()) return shape_root(data,p);
  const double c = std::exp(p);
  const double w = p > 36 || data.anchor<data.hi ? 0 : p+special::log_expm1_from_log(-p);
  const double b = data.free_b() ? std::max(1.,1/c)/data.width : data.b;
  if (x.b==0) x = Point{p,w,b};
  if (!(x.b>0 && std::isfinite(x.b) && std::isfinite(x.w))) return x;
  auto f = evaluate(data,x);
  for (int i = 1; i <= data.cap; ++i) {
    x.it = i;
    x.ll = static_cast<double>(f.l);
    if (!(std::isfinite(x.ll) && f.det()>0)) return x;
    const double m = f.dm(), s = f.ds();
    const double loga = (std::isinf(p) ? -x.w : p-x.w)/x.b;
    const double error = std::max(std::abs(s),std::abs(m/x.b+loga*s));
    if (std::isfinite(error) && error <= std::max(8e-16,std::min(1e-13,data.tol/16))) {
      x.ok = true;
      return x;
    }
    if (!std::isfinite(error)) return x;
    double step = s < -.75 ? -.75/s : 1;
    bool improved = false;
    for (int j = 0; j < data.cap; ++j, step *= .5) {
      Point next{p,x.w+step*m,x.b*(1+step*s)};
      const auto trial = evaluate(data,next);
      const double ll = static_cast<double>(trial.l);
      if (std::isfinite(ll) && ll+8e-15*(std::abs(x.ll)+data.n()) >=
          x.ll+1e-4*step*static_cast<double>(m*f.m+s*f.s)) {
        x = next;
        f = trial;
        improved = true;
        break;
      }
    }
    if (!improved) return x;
  }
  return x;
}

}  // namespace pgw_detail
}  // namespace cppunivariate
