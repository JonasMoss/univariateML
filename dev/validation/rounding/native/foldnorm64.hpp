// Held physical location or scale. See foldnorm64.md.
#pragma once
#include "arb64.hpp"
#include <vector>

namespace certified64::foldnorm {
enum class Held { Mu, Sigma };

namespace detail {
using balls::Ball;
using Word = std::uint64_t;
constexpr Word infinity = Word(0x7ff) << 52;

inline double value(Word w) {
  double d;
  std::memcpy(&d, &w, sizeof d);
  return d;
}

// Sign of the maximizing parameter minus a positive rounding cut.
// base = sum(x) for free mu and sum((x-mu)^2) for free sigma.
inline std::optional<int> compare(const std::vector<double>& xs, Held held,
                                  const Ball& fixed, const Ball& base,
                                  bool reflected, Word w) {
  for (int bits : {160, 384, 1280, 4608}) {
    balls::Precision guard(bits);
    const Ball next = w+1 == infinity ? balls::pow2(1024) : Ball::binary(value(w+1));
    const Ball cut = (Ball::binary(value(w))+next)/2;
    const Ball mu = held == Held::Mu ? fixed : cut;
    const Ball s = held == Held::Sigma ? fixed : cut;
    const Ball v = s*s;
    if (held == Held::Sigma) {
      // Every positive x contributes strictly less than x, even if
      // the exponentially small deficit is invisible at this precision.
      if (arb_le(base.raw(), (xs.size()*mu).raw())) return -1;
      Ball score = -(xs.size()*mu);
      for (double x : xs) {
        Ball t;
        const Ball z = Ball::binary(x);
        arb_tanh(t.raw(), (z*mu/v).raw(), bits);
        score += z*t;
      }
      if (score > 0) return 1;
      if (score < 0) return -1;
    } else {
      Ball score = base-xs.size()*v;
      if (score > 0) return 1;
      if (arb_is_zero(score.raw())) return reflected ? 1 : 0;
      for (double x : xs) {
        if (!x || !reflected) continue;
        const Ball p = mu*Ball::binary(x);
        const Ball q = balls::exp(-2*p/v);
        score += 4*p*q/(1+q);
      }
      if (score > 0) return 1;
      if (score < 0) return -1;
    }
  }
  return {};
}
}  // namespace detail

inline Result<1> fit(const std::vector<double>& xs, Held held, double fixed) {
  using namespace detail;
  if (xs.empty() || !std::isfinite(fixed) || fixed < 0 ||
      (held == Held::Sigma && fixed == 0)) return {Status::Invalid};
  for (double x : xs)
    if (!std::isfinite(x) || x < 0) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};

  // Exact dyadic sums, including a squared residual spanning all exponents.
  balls::Precision exact(4608);
  const Ball h = Ball::binary(fixed);
  Ball base, squares;
  bool reflected = false;
  for (double x : xs) {
    const Ball z = Ball::binary(x);
    if (held == Held::Sigma) {
      squares += z*z;
      base += z;
    } else {
      base += (z-h)*(z-h);
      reflected |= x > 0 && fixed > 0;
    }
  }
  if (held == Held::Sigma && arb_le(squares.raw(), (xs.size()*h*h).raw()))
    return {Status::Certified, std::array<double,1>{0.0}};
  if (held == Held::Mu && arb_is_zero(base.raw())) return {Status::Unbounded};

  Word lo = 0, hi = infinity;
  while (lo < hi) {
    const Word w = lo+(hi-lo)/2;
    const auto sign = compare(xs, held, h, base, reflected, w);
    if (!sign) return {Status::Unresolved};
    if (*sign > 0 || (*sign == 0 && (w & 1))) lo = w+1;
    else hi = w;
  }
  if (lo == infinity) return {Status::OutOfRange};
  return {Status::Certified, std::array<double,1>{value(lo)}, held == Held::Sigma || lo != 0};
}
}  // namespace certified64::foldnorm
