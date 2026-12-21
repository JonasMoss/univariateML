// One-free-parameter research verifier. See ../held.md for the error budget.
#pragma once
#include "profile64.hpp"

namespace held64 {
typedef certified64::Family Family;
// Center means location on the real axis or scale on the positive axis.
typedef certified64::Free Free;
struct Result {
  profile32::Status status;
  double value = 0;
};

namespace detail {
typedef profile64::detail::DD DD;

struct Model {
  Family family;
  Free free;
  double fixed, mu;
  bool real() const { return family==Family::Gumbel || family==Family::Logistic; }
  bool logistic() const { return family==Family::Logistic || family==Family::LogLogistic; }
  bool center() const { return free==Free::Center; }
  int direction() const {
    if (center()) return family==Family::Weibull ? 1 : -1;
    return real() ? 1 : -1;
  }
};

// Binary64 proposal only. The sign here never enters a certificate.
inline double propose(cppunivariate::span x, Model m) {
  double lo = m.real() && m.center() ? -0x1p16 : 0x1p-16, hi = 0x1p16;
  for (int i=0; i<128; ++i) {
    const double v = (lo+hi)/2;
    if (v==lo || v==hi) break;
    const double a = m.center() ? v : m.fixed;
    const double b = m.center() ? m.fixed : v;
    double score = 0;
    for (double obs : x) {
      const double y = obs-m.mu;
      double t = m.real() ? (a-y)/b : b*std::log(a/y);
      if (m.family==Family::Weibull) t = -t;
      const double f = m.logistic() ? std::tanh(t/2) : std::expm1(std::min(t,60.));
      score += m.center() ? f : t*f-1;
    }
    if (m.direction()*score>0) lo = v;
    else hi = v;
  }
  return lo;
}

inline DD term(double obs, Model m, DD cut, bool& dominates) {
  const DD a = m.center() ? cut : DD(m.fixed);
  const DD b = m.center() ? DD(m.fixed) : cut;
  DD t;
  if (m.real()) {
    t = (certified64::two_sum(a.hi,-obs)+a.lo)/b;
  } else {
    const DD y = certified64::two_sum(obs,-m.mu);
    const bool above = a.hi>y.hi || (a.hi==y.hi && a.lo>=y.lo);
    const DD gap = above ? a-y : y-a;
    t = b*profile64::detail::log_increment(gap,above ? y : a);
    if (above==(m.family==Family::Weibull)) t = -t;
  }
  if (!m.logistic() && t.hi>60) {
    dominates = true;
    return 0;
  }
  DD f;
  if (std::abs(t.hi)>60) {
    f = t.hi>0 ? 1. : -1.;
  } else {
    const DD e = profile64::detail::exponential(t);
    f = m.logistic() ? (e-1)/(e+1) : e-1;
  }
  return m.center() ? f : t*f-1;
}

struct Sum { DD value; double magnitude; };

inline Sum reduce(cppunivariate::span x, Model m, DD cut, bool& dominates) {
  if (x.size()>16) {
    const auto n = x.size()/2;
    const auto a = reduce({x.data(),n},m,cut,dominates);
    const auto b = reduce({x.data()+n,x.size()-n},m,cut,dominates);
    return {a.value+b.value,a.magnitude+b.magnitude};
  }
  Sum result{};
  for (double obs : x) {
    const DD v = term(obs,m,cut,dominates);
    result.value = result.value+v;
    result.magnitude += std::abs(v.hi);
  }
  return result;
}

// Sign of target minus cut. Unknown denotes insufficient separation.
inline certified64::Sign sign(cppunivariate::span x, Model m, double v, bool upper) {
  const DD cut = certified64::two_sum(v,certified64::cell(v).gap(upper)/2);
  bool dominates = false;
  const auto sum = reduce(x,m,cut,dominates);
  if (!dominates && !(std::abs(sum.value.hi)>1e-20*(x.size()+sum.magnitude)))
    return certified64::Sign::Unknown;
  const int direction = dominates || sum.value.hi>0 ? m.direction() : -m.direction();
  return direction>0 ? certified64::Sign::Above : certified64::Sign::Below;
}
}  // namespace detail

inline Result fit(cppunivariate::span x, Family family, Free free, double fixed,
                  double mu=0.) {
  constexpr Result invalid{profile32::Status::Invalid};
  constexpr Result retry{profile32::Status::Unresolved};
  if (!certified64::supported_environment() || x.size()>(1u<<24)) return retry;
  const detail::Model m{family,free,fixed,mu};
  if (family<Family::Weibull || family>Family::LogLogistic ||
      x.empty() || !std::isfinite(fixed) || !std::isfinite(mu) ||
      (family!=Family::Frechet && mu!=0) ||
      (!m.center() && free!=(m.real() ? Free::Spread : Free::Shape)) ||
      ((!m.real() || m.center()) && fixed<=0)) return invalid;
  bool safe = std::abs(fixed)<=0x1p16 && std::abs(mu)<=0x1p16 &&
              ((m.real() && !m.center()) || fixed>=0x1p-16);
  bool collapsed = !m.center();
  for (double v : x) {
    if (!std::isfinite(v) || (!m.real() && v<=mu)) return invalid;
    safe = safe && std::abs(v)<=0x1p16 && (m.real() || v-mu>=0x1p-16);
    if (collapsed && safe) {
      const auto y = certified64::two_sum(v,-mu);
      collapsed = y.hi==fixed && y.lo==0;
    }
  }
  if (!safe) return retry;
  if (collapsed) return {profile32::Status::Unbounded};
  double v = detail::propose(x,m);
  for (int i=0; i<64; ++i) {
    if (!(std::abs(v)>=0x1p-16 && std::abs(v)<=0x1p16)) return retry;
    const auto lower = detail::sign(x,m,v,false);
    const auto upper = detail::sign(x,m,v,true);
    if (certified64::cell(v).contains(lower,upper)) return {profile32::Status::Certified,v};
    if (lower==certified64::Sign::Unknown || upper==certified64::Sign::Unknown) return retry;
    v = std::nextafter(v,lower==certified64::Sign::Below ? -INFINITY : INFINITY);
  }
  return retry;
}
}  // namespace held64
