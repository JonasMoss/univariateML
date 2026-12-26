// Optional FLINT 3 dependency for the discrete joint pilots.
#pragma once
#include "result64.hpp"
#include <cmath>
#include <cstdint>
#include <cstring>
#include <limits>
#include <type_traits>
#include <utility>
#include <flint/arb.h>

namespace certified64::balls {
inline thread_local slong prec = 192;
struct Precision {
  slong saved = prec;
  explicit Precision(slong bits) { prec = bits; }
  ~Precision() { prec = saved; }
  Precision(const Precision&) = delete;
  Precision& operator=(const Precision&) = delete;
};

class Ball {
  arb_t x;
public:
  Ball() { arb_init(x); }
  template<class I, std::enable_if_t<std::is_integral_v<I>, int> = 0>
  Ball(I v) : Ball() {
    static_assert(sizeof(I) <= sizeof(slong));
    if constexpr (std::is_signed_v<I>) arb_set_si(x,v);
    else arb_set_ui(x,v);
  }
  static Ball binary(double d) { Ball r; arb_set_d(r.x,d); return r; }
  Ball(const Ball& a) : Ball() { arb_set(x,a.x); }
  Ball(Ball&& a) noexcept : Ball() { arb_swap(x,a.x); }
  Ball& operator=(Ball a) { arb_swap(x,a.x); return *this; }
  ~Ball() { arb_clear(x); }
  arb_ptr raw() { return x; }
  arb_srcptr raw() const { return x; }
  bool finite() const { return arb_is_finite(x); }
  bool contains_zero() const { return arb_contains_zero(x); }
  Ball mid() const { Ball r; arb_get_mid_arb(r.x,x); return r; }
  Ball upper() const { Ball r; arb_get_ubound_arf(arb_midref(r.x),x,prec); return r; }
  Ball abs_upper() const { Ball r; arb_get_abs_ubound_arf(arb_midref(r.x),x,prec); return r; }
  Ball operator-() const { Ball r; arb_neg(r.x,x); return r; }
  friend bool operator<(const Ball& a,const Ball& b) { return arb_lt(a.x,b.x); }
  friend bool operator>(const Ball& a,const Ball& b) { return b < a; }
  friend Ball operator+(const Ball& a,const Ball& b) {
    Ball r; arb_add(r.x,a.x,b.x,prec); return r;
  }
  Ball& operator+=(const Ball& b) { arb_add(x,x,b.x,prec); return *this; }
  friend Ball operator-(const Ball& a,const Ball& b) {
    Ball r; arb_sub(r.x,a.x,b.x,prec); return r;
  }
  Ball& operator-=(const Ball& b) { arb_sub(x,x,b.x,prec); return *this; }
  friend Ball operator*(const Ball& a,const Ball& b) {
    Ball r; arb_mul(r.x,a.x,b.x,prec); return r;
  }
  Ball& operator*=(const Ball& b) { arb_mul(x,x,b.x,prec); return *this; }
  friend Ball operator/(const Ball& a,const Ball& b) {
    Ball r; arb_div(r.x,a.x,b.x,prec); return r;
  }
  Ball& operator/=(const Ball& b) { arb_div(x,x,b.x,prec); return *this; }
};
inline Ball sqrt(const Ball& a) {
  Ball r; arb_sqrt(r.raw(),a.raw(),prec); return r;
}
inline Ball exp(const Ball& a) {
  Ball r; arb_exp(r.raw(),a.raw(),prec); return r;
}
inline Ball log(const Ball& a) {
  Ball r; arb_log(r.raw(),a.raw(),prec); return r;
}
inline Ball expm1(const Ball& a) {
  Ball r; arb_expm1(r.raw(),a.raw(),prec); return r;
}
inline Ball log1p(const Ball& a) {
  Ball r; arb_log1p(r.raw(),a.raw(),prec); return r;
}
inline Ball abs(const Ball& a) {
  Ball r; arb_abs(r.raw(),a.raw()); return r;
}
inline Ball pi() { Ball r; arb_const_pi(r.raw(),prec); return r; }
inline Ball pow2(slong e) { Ball r(1); arb_mul_2exp_si(r.raw(),r.raw(),e); return r; }
inline Ball error(const Ball& radius) { Ball r; arb_add_error(r.raw(),radius.raw()); return r; }

// The midpoint conversion proposes a word only. Check both exact dyadic
// cell boundaries, including the overflow cut and the sign of rounded zero.
inline std::optional<double> rounded(const Ball& x) {
  static_assert(std::numeric_limits<double>::is_iec559 && sizeof(double)==8);
  if (!x.finite()) return {};
  const double d = arf_get_d(arb_midref(x.raw()),ARF_RND_NEAR);
  if (!std::isfinite(d)) return {};
  if (d == 0 && !(std::signbit(d) ? x < 0 : arb_is_zero(x.raw()) || x > 0)) return {};
  std::uint64_t w;
  std::memcpy(&w,&d,sizeof w);
  Precision guard(80);
  const auto cut = [d](double direction) {
    const double next = std::nextafter(d,direction);
    Ball y = std::isfinite(next) ? Ball::binary(next) : (d < 0 ? -pow2(1024) : pow2(1024));
    return (Ball::binary(d)+y)/2;
  };
  const Ball l = cut(-INFINITY), r = cut(INFINITY);
  if (w & 1) {
    if (!(l < x && x < r)) return {};
  } else if (!arb_le(l.raw(),x.raw()) || !arb_le(x.raw(),r.raw())) return {};
  return d;
}

struct Derivatives { Ball g,h,p,q,r; };

// Krawczyk image in the chart (u+s, b*(1+t)). The callback supplies
// score and negative Hessian in (u,b). Only strict inclusion sets box.
// The Boolean controls further Newton proposals independently of inclusion.
template<class F>
bool step(const F& derivatives, Ball& u, Ball& b, std::optional<std::pair<Ball,Ball>>& box) {
  box.reset();
  auto z = derivatives(u,b);
  if (!z || !(b > 0)) return false;
  auto [g,h,p,q,r] = *z;
  h *= b; q *= b; r *= b*b;
  Ball det = p*r-q*q;
  if (!(det > 0)) return false;
  const Ball c = (r/det).mid(), d = (-q/det).mid(), e = (p/det).mid();
  if (!(c*e-d*d > 0)) return false;
  const Ball du = c*g+d*h, db = d*g+e*h;
  if (!du.finite() || !db.finite()) return false;
  const Ball norm = du.abs_upper() > db.abs_upper() ? du.abs_upper() : db.abs_upper();
  if (norm < pow2(-32)) {
    const Ball radius = (2*norm+pow2(-prec)).upper();
    const Ball unit = error(radius);
    z = derivatives(u+unit,b*(1+unit));
    if (z) {
      const Ball P = z->p, Q = b*z->q, R = b*b*z->r;
      const Ball s = du+(1-c*P-d*Q)*unit-(c*Q+d*R)*unit;
      const Ball t = db-(d*P+e*Q)*unit+(1-d*Q-e*R)*unit;
      if (s.abs_upper() < radius && t.abs_upper() < radius)
        box = std::make_pair(u+s,b*(1+t));
    }
  }
  const Ball damp = 2*norm > 1 ? 2*norm : Ball(1);
  u = (u+du.mid()/damp).mid();
  b = (b*(1+db.mid()/damp)).mid();
  return !(du.contains_zero() && db.contains_zero());
}
}  // namespace certified64::balls
