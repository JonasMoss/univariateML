// Optional certificate producer for Generic.ArbReplay. No Arb endpoint
// or reduction choice is trusted by the Lean verifier.
#pragma once
#include "arb64.hpp"
#include <algorithm>
#include <string>

namespace certified64::replay {
namespace detail {
inline std::string decimal(const fmpz_t z) {
  char* p = fmpz_get_str(nullptr, 10, z);
  std::string result(p);
  flint_free(p);
  return result;
}

// Serialize a dyadic interval as two integer mantissas and one exponent.
// Leave room for independent verification at a different precision.
inline std::string interval(balls::Ball b, slong bits, balls::Ball* lo=nullptr, balls::Ball* hi=nullptr) {
  if (bits && !arb_is_one(b.raw()))
    arb_add_error_2exp_si(b.raw(), arf_abs_bound_lt_2exp_si(arb_midref(b.raw())) - bits);
  fmpz_t lower, upper, exponent;
  fmpz_init(lower);
  fmpz_init(upper);
  fmpz_init(exponent);
  arb_get_interval_fmpz_2exp(lower, upper, exponent, b.raw());
  const auto result = decimal(lower)+" "+decimal(upper)+" "+decimal(exponent);
  if (lo) arb_set_fmpz_2exp(lo->raw(),lower,exponent);
  if (hi) arb_set_fmpz_2exp(hi->raw(),upper,exponent);
  fmpz_clear(lower);
  fmpz_clear(upper);
  fmpz_clear(exponent);
  return result;
}
}  // namespace detail

// The verifier checks exp(x/m) by Taylor bounds and raises the resulting
// interval to m. The negative tail has a separate absolute bound.
inline std::string exponential(const balls::Ball& x) {
  if (!x.finite() || !(x < 1025)) return {};
  if (x < -4096) return "0 4096 0 0 0 0 1 -4096";
  if (x < -1024) return "0 0 0 0 0 0 1 -1024";
  if (!(x > -1025)) return {};
  balls::Precision guard(256);
  const slong m = std::max<slong>(1, arf_get_si(arb_midref(x.abs_upper().raw()), ARF_RND_CEIL));
  const auto base = balls::exp(x/m);
  const auto value = balls::exp(x);
  return std::to_string(m)+" 60 "+detail::interval(base,215)+" "+detail::interval(value,180);
}

// Absolute slack lets the two independently certified exponentials
// separate the base even when its logarithm is close to zero.
inline std::string logarithm(const balls::Ball& x, balls::Ball& lo, balls::Ball& hi) {
  if (!x.finite() || !(x>0)) return {};
  balls::Precision guard(256);
  auto l=balls::log(x);
  if (!arb_is_zero(l.raw())) arb_add_error_2exp_si(l.raw(),-170);
  const auto fields=detail::interval(l,0,&lo,&hi);
  const auto a=exponential(lo), b=exponential(hi);
  if (a.empty() || b.empty()) return {};
  return fields+" "+a+" "+b;
}

inline std::string power(const balls::Ball& x, const balls::Ball& y) {
  balls::Ball lo,hi;
  const auto log=logarithm(x,lo,hi);
  if (log.empty() || !y.finite()) return {};
  if (y<0) std::swap(lo,hi);
  balls::Precision guard(384);
  const auto a=exponential(lo*y), b=exponential(hi*y);
  if (a.empty() || b.empty()) return {};
  return log+" "+a+" "+b;
}
}  // namespace certified64::replay
